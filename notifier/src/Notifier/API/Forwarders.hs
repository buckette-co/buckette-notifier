{-# LANGUAGE LambdaCase #-}
-- | Handlers of 'Notifier.API.Definition.ForwardersAPI': forwarders on a
-- channel, managed with the admin secret (control-plane's proxy is the
-- intended caller).
module Notifier.API.Forwarders
  ( forwardersServer
  , previewHandler
  , maxForwardersPerChannel
  ) where

import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BSL
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import Notifier.API.Definition (ForwardersAPI)
import Notifier.AdminSecret (requireAdminConfigured)
import Notifier.App (Env (..), withDb)
import Notifier.Crypto qualified as Crypto
import Notifier.DB.Forwarders (Forwarder (..), ForwarderPatch (..), NewForwarder (..))
import Notifier.DB.Forwarders qualified as Forwarders
import Notifier.DB.Queries (ChannelInfo (..), SealedSecret (..))
import Notifier.DB.Queries qualified as Queries
import Notifier.Forward.Buckette (defaultEvents, renderTest, validEventName)
import Notifier.Forward.Send (SendResult (..), Outcome (..), sendMessage)
import Notifier.Forward.Target (Target (..), credentialHint, validateCredential)
import Notifier.Forward.Template (consoleUrlOf, forwarderInfo, preview, saveCheck, testMessage)
import TramajLibraries.Forwarder (ForwarderInfo, normaliseConsoleUrl)
import Notifier.Types (ChannelId, ChannelKind (..))
import Notifier.Types.Forwarders
import Servant

forwardersServer :: Env -> Server ForwardersAPI
forwardersServer env ecid mSecret =
  createH :<|> listH :<|> patchH :<|> deleteH :<|> testH
  where
    guarded :: (ChannelId -> Handler a) -> Handler a
    guarded k = do
      requireAdmin env mSecret
      cid <- either (const (throwError noSuchChannel)) pure ecid
      k cid

    createH req = guarded $ \cid -> createForwarder env cid req
    listH = guarded $ \cid -> do
      _ <- requireChannel env cid
      map toResp <$> liftIO (withDb env (Forwarders.listForwarders cid))
    patchH efid req = guarded $ \cid -> do
      fid <- requireForwarderId efid
      patchForwarder env cid fid req
    deleteH efid = guarded $ \cid -> do
      fid <- requireForwarderId efid
      gone <- liftIO (withDb env (Forwarders.deleteForwarder cid fid))
      if gone then pure NoContent else throwError noSuchForwarder
    testH efid = guarded $ \cid -> do
      fid <- requireForwarderId efid
      testForwarder env cid fid

-- | __Fails closed__, unlike @POST \/channels@ and the older admin routes:
-- with no admin secret configured, every call is refused. These routes
-- store credentials and send to third parties; there is no local-dev
-- convenience worth leaving them open for.
requireAdmin :: Env -> Maybe Text -> Handler ()
requireAdmin = requireAdminConfigured

noSuchChannel :: ServerError
noSuchChannel = err404 { errBody = "no such channel" }

noSuchForwarder :: ServerError
noSuchForwarder = err404 { errBody = "no such forwarder on this channel" }

requireForwarderId :: Either String UUID -> Handler UUID
requireForwarderId = either (const (throwError noSuchForwarder)) pure

requireChannel :: Env -> ChannelId -> Handler ChannelInfo
requireChannel env cid =
  maybe (throwError noSuchChannel) pure =<< liftIO (withDb env (Queries.getChannel cid))

-- | A channel may hold this many forwarders.
maxForwardersPerChannel :: Int
maxForwardersPerChannel = 20

createForwarder :: Env -> ChannelId -> CreateForwarderRequest -> Handler ForwarderResp
createForwarder env cid req = do
  channel <- requireChannel env cid
  unless (ciKind channel == KindBudgetz && isJust (ciSecret channel)) $
    throwError err409
      { errBody = "forwarders can only be attached to a signed \"buckette\" channel (one created with ccrqSecret)" }
  label <- checkLabel (cfrqLabel req)
  events <- checkEvents (fromMaybe [] (cfrqEvents req))
  metadata <- maybe (pure emptyObject) checkMetadata (cfrqMetadata req)
  let template = cfrqTemplate req >>= nonBlank
      info = forwarderInfo (cfrqTarget req) label (consoleUrlOf metadata)
  forM_ template $ checkTemplateOrRefuse (cfrqTarget req) info (effectiveEvents (cfrqTarget req) events)
  (sealed, hint) <- sealCredential env (cfrqTarget req) (cfrqSecret req)
  existing <- liftIO (withDb env (Forwarders.listForwarders cid))
  when (length existing >= maxForwardersPerChannel) $
    throwError err409 { errBody = "this channel already has the most forwarders it may have (20)" }
  mF <- liftIO $ withDb env $ Forwarders.insertForwarder NewForwarder
    { nfChannelId = cid, nfTarget = cfrqTarget req, nfLabel = label
    , nfEvents = events, nfSealed = sealed, nfHint = hint
    , nfTemplate = template, nfMetadata = metadata }
  maybe (throwError err500 { errBody = "the forwarder was not stored" }) (pure . toResp) mF

patchForwarder :: Env -> ChannelId -> UUID -> UpdateForwarderRequest -> Handler ForwarderResp
patchForwarder env cid fid req = do
  existing <- maybe (throwError noSuchForwarder) pure
                =<< liftIO (withDb env (Forwarders.getForwarder cid fid))
  label <- traverse checkLabel (ufrqLabel req)
  events <- traverse checkEvents (ufrqEvents req)
  metadata <- traverse checkMetadata (ufrqMetadata req)
  -- The template after this patch: 'Just Nothing' clears it.
  let newTemplate = fmap nonBlank (ufrqTemplate req)
      template = fromMaybe (fTemplate existing) newTemplate
      info = forwarderInfo (fTarget existing) (fromMaybe (fLabel existing) label)
               (consoleUrlOf (fromMaybe (fMetadata existing) metadata))
      -- Checked again when the template or the events change: narrowing
      -- the events cannot be refused, widening them can.
      recheck = isJust newTemplate || isJust events
  when recheck $
    forM_ template $ checkTemplateOrRefuse (fTarget existing) info
      (effectiveEvents (fTarget existing) (fromMaybe (fEvents existing) events))
  secret <- traverse (sealCredential env (fTarget existing)) (ufrqSecret req)
  mF <- liftIO $ withDb env $ Forwarders.patchForwarder cid fid ForwarderPatch
    { fpLabel = label, fpEvents = events, fpEnabled = ufrqEnabled req, fpSecret = secret
    , fpTemplate = newTemplate, fpMetadata = metadata }
  maybe (throwError noSuchForwarder) (pure . toResp) mF

-- | Renders a sample and sends it now, outside the outbox. Changes nothing
-- on the forwarder (no last success or error, no failure count, no template
-- error), and works on a disabled one, so a new credential can be tried
-- before the forwarder is enabled again.
--
-- Slack and Discord: the sample of the forwarder's first effective event
-- that has one (@tramaj-libraries@' samples), through its template when it
-- has one; a template that fails sends the built-in message, and the
-- answer's detail says so. With no such sample, the fixed one
-- ('Notifier.Forward.Buckette.sampleEvent').
--
-- PagerDuty's test is two messages ('renderTest'): an @info@ trigger and
-- the resolve that closes it. The answer is the first one that was not
-- delivered, or the last; a trigger accepted and a resolve refused says
-- that the test incident is still open.
testForwarder :: Env -> ChannelId -> UUID -> Handler TestForwarderResponse
testForwarder env cid fid = do
  f <- maybe (throwError noSuchForwarder) pure =<< liftIO (withDb env (Forwarders.getForwarder cid fid))
  masterKey <- maybe (throwError masterKeyMissing) pure (envSecretsMasterKey env)
  credential <- either (const (throwError err500 { errBody = "this forwarder's credential cannot be read" })) (pure . TE.decodeUtf8Lenient)
    (Crypto.decryptSecret masterKey (ssNonce (fSealed f)) (ssCiphertext (fSealed f)))
  now <- liftIO getCurrentTime
  let info = forwarderInfo (fTarget f) (fLabel f) (consoleUrlOf (fMetadata f))
  templated <- case fTarget f of
    TargetPagerDuty -> pure Nothing
    target -> liftIO (testMessage target info (fTemplate f) (effectiveEvents target (fEvents f)))
  let messages = maybe (renderTest (fTarget f) now) (\(body, _) -> [body]) templated
      fellBack = templated >>= snd
      send = sendMessage (envHttpManager env) (envOrigins env) (fTarget f) credential
      sendAll [] = pure Nothing
      sendAll [b] = Just <$> send b
      sendAll (b : bs) = do
        r <- send b
        if srOutcome r == Delivered
          then fmap (fmap (\later -> if srOutcome later == Delivered then later else openedNotClosed later)) (sendAll bs)
          else pure (Just r)
      openedNotClosed r = r { srDetail = "the test incident was opened but its resolve was not accepted (" <> srDetail r <> "): resolve it by hand" }
  result <- maybe (throwError err500 { errBody = "the sample event did not render" }) pure
    =<< liftIO (sendAll messages)
  pure TestForwarderResponse
    { tfrOk = srOutcome result == Delivered
    , tfrStatus = srStatus result
    , tfrDetail = maybe id (\err d -> "the template failed (" <> err <> "), so the built-in message was sent: " <> d) fellBack (srDetail result)
    }

-- | @POST \/admin\/forwarders\/preview@ ('preview'). 400 when the event
-- has no sample or the Console URL is not one the context would keep.
previewHandler :: Env -> Maybe Text -> PreviewRequest -> Handler PreviewResponse
previewHandler env mSecret req = do
  requireAdmin env mSecret
  label <- maybe (pure "preview") checkLabel (prLabel req)
  console <- case prConsoleUrl req of
    Nothing -> pure Nothing
    Just raw | T.null (T.strip raw) -> pure Nothing
    Just raw -> maybe (throwError err400 { errBody = "consoleUrl must be an https:// URL (http:// only on localhost)" }) (pure . Just) (normaliseConsoleUrl raw)
  r <- liftIO (preview (prTarget req) (forwarderInfo (prTarget req) label console) (prTemplate req) (prEvent req))
  maybe (throwError err400 { errBody = utf8 ("there is no sample for the event " <> T.take 80 (prEvent req)) }) pure r

-- | The save check ('saveCheck') as a 400 naming the sample that failed.
checkTemplateOrRefuse :: Target -> ForwarderInfo -> [Text] -> Text -> Handler ()
checkTemplateOrRefuse target info events source = do
  r <- liftIO (saveCheck target info events source)
  either (\m -> throwError err400 { errBody = utf8 ("the template was not saved: " <> m) }) pure r

-- | A forwarder's events, its default set when it lists none.
effectiveEvents :: Target -> [Text] -> [Text]
effectiveEvents target [] = defaultEvents target
effectiveEvents _ evs = evs

-- | Forwarder metadata: an object whose keys are reserved @buckette\/@
-- keys the notifier knows, today only @buckette\/console-url@ (a string
-- of at most 2000 characters, or @null@). Anything else is a 400, so the
-- column does not become a general store.
checkMetadata :: Value -> Handler Value
checkMetadata = \case
  Null -> pure emptyObject
  v@(Object o) -> do
    forM_ (KeyMap.toList o) $ \(k, val) -> case (Key.toText k, val) of
      ("buckette/console-url", String s) | T.length s <= 2000 -> pure ()
      ("buckette/console-url", Null) -> pure ()
      ("buckette/console-url", _) ->
        throwError err400 { errBody = "metadata buckette/console-url must be a string of at most 2000 characters" }
      (other, _) ->
        throwError err400 { errBody = utf8 ("unknown forwarder metadata key: " <> T.take 80 other <> " (the only one is buckette/console-url)") }
    pure v
  _ -> throwError err400 { errBody = "forwarder metadata must be an object" }

emptyObject :: Value
emptyObject = Object KeyMap.empty

nonBlank :: Text -> Maybe Text
nonBlank t = if T.null (T.strip t) then Nothing else Just t

masterKeyMissing :: ServerError
masterKeyMissing =
  err503 { errBody = "NOTIFIER_SECRETS_MASTER_KEY is not configured: forwarders are unavailable on this notifier" }

-- | Validates and encrypts a credential. The 400's body is
-- 'validateCredential''s message, which never repeats the value.
sealCredential :: Env -> Target -> Text -> Handler (SealedSecret, Text)
sealCredential env target raw = do
  cred <- either (\m -> throwError err400 { errBody = utf8 m }) pure (validateCredential target raw)
  masterKey <- maybe (throwError masterKeyMissing) pure (envSecretsMasterKey env)
  (ct, nonce) <- liftIO (Crypto.encryptSecret masterKey (TE.encodeUtf8 cred))
  pure (SealedSecret { ssCiphertext = ct, ssNonce = nonce }, credentialHint target cred)

checkLabel :: Text -> Handler Text
checkLabel raw
  | T.null label = throwError err400 { errBody = "a forwarder needs a label" }
  | T.length label > 100 = throwError err400 { errBody = "a label is at most 100 characters" }
  | otherwise = pure label
  where label = T.strip raw

checkEvents :: [Text] -> Handler [Text]
checkEvents evs = do
  when (length evs > 64) $ throwError err400 { errBody = "at most 64 event names" }
  forM_ evs $ \ev -> unless (validEventName ev) $
    throwError err400 { errBody = utf8 ("not an event name: " <> T.take 80 ev) }
  pure (nub evs)

toResp :: Forwarder -> ForwarderResp
toResp f = ForwarderResp
  { frId = fId f
  , frChannelId = fChannelId f
  , frTarget = fTarget f
  , frLabel = fLabel f
  , frEvents = fEvents f
  , frEffectiveEvents = effectiveEvents (fTarget f) (fEvents f)
  , frSecretHint = fSecretHint f
  , frEnabled = fEnabled f
  , frDisabledReason = fDisabledReason f
  , frPausedUntil = fPausedUntil f
  , frQueued = fQueued f
  , frCreatedAt = fCreatedAt f
  , frLastOkAt = fLastOkAt f
  , frLastErrorAt = fLastErrorAt f
  , frLastError = fLastError f
  , frTemplate = fTemplate f
  , frTemplateSetAt = fTemplateSetAt f
  , frTemplateFailures = fTemplateFailures f
  , frTemplateError = fTemplateError f
  , frTemplateErrorAt = fTemplateErrorAt f
  }

utf8 :: Text -> BSL.ByteString
utf8 = BSL.fromStrict . TE.encodeUtf8

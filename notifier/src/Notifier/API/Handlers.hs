module Notifier.API.Handlers
  ( server
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch, displayException, mask_, onException)
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (Object, String))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder, byteString, lazyByteString)
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (partition)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDv4
import Network.HTTP.Types (HeaderName, hAuthorization, hContentType, status200, status401, status404)
import Network.Wai (Request, queryString, requestHeaders, responseLBS, responseStream)
import Network.Wai.EventSource.EventStream (ServerEvent (..), eventToBuilder)
import Notifier.API.Definition (NotifierAPI)
import Notifier.API.Forwarders (forwardersServer, previewHandler)
import Notifier.AdminSecret (requireAdminConfigured, requireAdminOrUnconfigured)
import Notifier.App (Env (..), withDb)
import Notifier.Crypto qualified as Crypto
import Notifier.Forward.Ingress (enqueueForwards)
import Notifier.DB.Queries (ChannelDiag (..), ChannelInfo (..))
import Notifier.DB.Queries qualified as Queries
import Notifier.Wayfinding (pollTokenRefusal)
import Notifier.Types
  ( ChannelDiagResp (..)
  , ChannelId (..)
  , ChannelKind (..)
  , ChannelToken (..)
  , CreateChannelRequest (..)
  , CreateChannelResponse (..)
  , PgTableUsageDetails
  , PollResponse (..)
  , pgTableUsageDetails
  )
import Servant
import System.IO (hPutStrLn, stderr)

server :: Env -> Server NotifierAPI
server env =
  healthHandler env
    :<|> createChannelHandler env
    :<|> deliverHandler env
    :<|> pollHandler env
    :<|> (\ecid -> Tagged (sseHandler env ecid))
    :<|> listChannelsHandler env
    :<|> deleteChannelHandler env
    :<|> pgTableUsageHandler env
    :<|> forwardersServer env
    :<|> previewHandler env

-- | Liveness includes the database now that channel state lives there --
-- an unreachable pool means the notifier can't serve any real request
-- anyway, so a health check that stayed 200 through that would just move
-- the failure to the first actual caller.
healthHandler :: Env -> Handler NoContent
healthHandler env = liftIO (withDb env (pure ())) >> pure NoContent

createChannelHandler :: Env -> Maybe Text -> CreateChannelRequest -> Handler CreateChannelResponse
createChannelHandler env mSecret req = do
  requireAdminOrUnconfigured env mSecret
  cid <- liftIO (ChannelId <$> UUIDv4.nextRandom)
  token <- liftIO (ChannelToken . UUID.toText <$> UUIDv4.nextRandom)
  now <- liftIO getCurrentTime
  let kind = fromMaybe KindNone (ccrqKind req)
  mSealed <- traverse (sealChannelSecret env kind) (ccrqSecret req)
  liftIO (withDb env (Queries.insertChannel cid token kind (ccrqMetadata req) mSealed now))
  pure CreateChannelResponse
    { ccrChannelId = cid, ccrToken = token, ccrKind = kind, ccrSigned = isJust mSealed }

-- | Checks and encrypts a signing secret given to @POST \/channels@.
--
-- Only a @"buckette"@ channel takes one: the signature it checks is the one
-- buckette-core puts on a delivery, and a @"none"@ channel stores whatever
-- it is sent, so a secret there would be stored and never used. Shorter
-- than 'minSecretLength' is refused rather than stored, since an HMAC key is
-- only as strong as it is long and the intended caller (control-plane's
-- Acquire) generates it. With no master key configured this answers 503:
-- the operator has to set @NOTIFIER_SECRETS_MASTER_KEY@, and storing the
-- secret in clear is not the fallback.
sealChannelSecret :: Env -> ChannelKind -> Text -> Handler Queries.SealedSecret
sealChannelSecret env kind secret = do
  case kind of
    KindBudgetz -> pure ()
    KindNone -> throwError err400 { errBody = "a signing secret is only accepted on a \"buckette\" channel" }
  when (T.length secret < minSecretLength) $
    throwError err400 { errBody = "a signing secret must be at least 16 characters" }
  masterKey <- maybe (throwError masterKeyMissing) pure (envSecretsMasterKey env)
  (ct, nonce) <- liftIO (Crypto.encryptSecret masterKey (TE.encodeUtf8 secret))
  pure Queries.SealedSecret { Queries.ssCiphertext = ct, Queries.ssNonce = nonce }

minSecretLength :: Int
minSecretLength = 16

masterKeyMissing :: ServerError
masterKeyMissing =
  err503 { errBody = "NOTIFIER_SECRETS_MASTER_KEY is not configured: signed channels are unavailable on this notifier" }

-- | Backlog (ep): same admin-secret gate as 'createChannelHandler',
-- reused verbatim rather than factored out for two call sites.
listChannelsHandler :: Env -> Maybe Text -> Handler [ChannelDiagResp]
listChannelsHandler env mSecret = do
  requireAdminOrUnconfigured env mSecret
  diags <- liftIO (withDb env Queries.listChannelDiagnostics)
  pure (map toResp diags)
  where
    toResp d = ChannelDiagResp
      { cdrChannelId      = cdId d
      , cdrKind           = cdKind d
      , cdrCreatedAt      = cdCreatedAt d
      , cdrLastNotifiedAt = cdLastNotifiedAt d
      , cdrLastFetchedAt  = cdLastFetchedAt d
      , cdrSigned         = cdSigned d
      }

-- | Admin-only manual channel deletion -- the push-shaped half of
-- "releasing a channel". Same admin-secret
-- gate as 'createChannelHandler'\/'listChannelsHandler'; 404s rather than a
-- silent 204 when the channel is already gone, so a caller retrying a
-- delete can tell "gone" from "never existed" the same way the rest of this
-- API's 404s already do.
--
-- The secret is checked before the id is looked at, so a malformed id tells
-- a caller without the secret nothing an unknown one would not.
deleteChannelHandler :: Env -> Either String ChannelId -> Maybe Text -> Handler NoContent
deleteChannelHandler env ecid mSecret = do
  requireAdminOrUnconfigured env mSecret
  cid <- requireChannelId ecid
  existed <- liftIO (withDb env (Queries.deleteChannel cid))
  if existed
    then pure NoContent
    else throwError noSuchChannel

-- | @GET \/admin\/diagnostics\/pg-table-usage@ -- per-table rows and bytes
-- of the notifier's own database. See 'Queries.pgTableUsageSql' for what is
-- read: Postgres' statistics and size functions, nothing is counted.
--
-- __Fails closed.__ With no admin secret configured the route answers 403,
-- where 'createChannelHandler', 'listChannelsHandler' and
-- 'deleteChannelHandler' let every caller through. Those three predate this
-- one and are left as they are; this one describes the deployment's
-- database (table names, sizes, the server's version) and has one intended
-- caller, control-plane's proxy, which always holds the secret. So there is
-- no local-dev convenience to preserve by leaving it open.
--
-- The two refusals carry different bodies on purpose: "not configured" is
-- an operator's problem to fix on this service, "invalid or missing" is the
-- caller's. Neither says anything about the secret itself.
pgTableUsageHandler :: Env -> Maybe Text -> Handler PgTableUsageDetails
pgTableUsageHandler env mSecret = do
  requireAdminConfigured env mSecret
  (mInfo, tables) <- liftIO (withDb env Queries.getPgTableUsage)
  info <- maybe (throwError err500 { errBody = "the database returned no row describing itself" }) pure mInfo
  pure (pgTableUsageDetails info tables)

-- | The one 404 every channel route answers with, whether the id is
-- well-formed and unknown or not a channel id at all.
noSuchChannel :: ServerError
noSuchChannel = err404 { errBody = "no such channel" }

-- | Turns 'Notifier.API.Definition.ChannelIdCapture'\'s lenient parse into
-- a 'ChannelId', or into the same 404 an unknown channel gets -- without a
-- database round trip, since an id that is not a UUID cannot name a row.
-- The parse error's text is dropped rather than echoed: it would only
-- distinguish the two cases this exists to make indistinguishable.
requireChannelId :: Either String ChannelId -> Handler ChannelId
requireChannelId = either (const (throwError noSuchChannel)) pure

-- | @POST \/ch\/:channelId@. In order: the channel must exist (404), the
-- body must be JSON (400), a challenge on a @"buckette"@ channel is echoed,
-- and anything else is queued -- after, on a channel with a signing secret,
-- the signature has been checked (401 when missing or wrong). On a signed
-- @"buckette"@ channel it is also rendered for each of the channel's
-- forwarders that sends its event ('enqueueForwards'), in the same
-- transaction.
--
-- __The challenge is answered unsigned, on purpose.__ buckette-core sends a
-- verification challenge without a signature (its @deliverChallenge@ has
-- no secret to sign with: it proves a URL before any webhook is stored), so
-- requiring one would make a signed channel unverifiable. The exemption
-- gives a forger nothing: the answer is the token the request itself
-- carried, and nothing is queued, forwarded or touched.
--
-- A channel with no secret (every channel created before migration 003, and
-- any created without one) is not checked at all, and a signature sent to
-- it is ignored: unsigned deliveries keep working exactly as before.
deliverHandler
  :: Env -> Either String ChannelId -> Maybe Text -> Maybe Text -> BSL.ByteString
  -> Handler Value
deliverHandler env ecid mEventHeader mSigHeader rawBody = do
  cid <- requireChannelId ecid
  mChannel <- liftIO (withDb env (Queries.getChannel cid))
  channel <- maybe (throwError noSuchChannel) pure mChannel
  body <- either (const (throwError err400 { errBody = "the request body is not JSON" })) pure
            (Aeson.eitherDecode rawBody :: Either String Value)
  case ciKind channel of
    KindBudgetz | Just token <- challengeToken mEventHeader body ->
      pure (Aeson.object ["challenge" Aeson..= token])
    _ -> do
      traverse_ (requireSignature env rawBody mSigHeader) (ciSecret channel)
      now <- liftIO getCurrentTime
      -- Forwarders hang off signed buckette channels only, and by now the
      -- signature has been checked. One transaction: the delivery is
      -- queued for its readers and for every forwarder, or for none.
      let forwards = ciKind channel == KindBudgetz && isJust (ciSecret channel)
      liftIO $ withDb env $ do
        Queries.enqueueEvent cid body now
        when forwards (enqueueForwards cid body)
      pure (Aeson.object [])

-- | Refuses the delivery unless its signature header is the HMAC-SHA256 of
-- the raw body under the channel's secret. A secret that cannot be opened
-- (no master key configured any more, or a different one) refuses too, with
-- a 503 or a 500: the channel asked for signed deliveries, and accepting
-- one unchecked would be the spoofing this exists to stop. The bodies say
-- nothing about the secret or the expected value.
requireSignature :: Env -> BSL.ByteString -> Maybe Text -> Queries.SealedSecret -> Handler ()
requireSignature env rawBody mSigHeader sealed = do
  masterKey <- maybe (throwError masterKeyMissing) pure (envSecretsMasterKey env)
  secret <- either (const (throwError err500 { errBody = "this channel's signing secret cannot be read" })) pure
              (Crypto.decryptSecret masterKey (Queries.ssNonce sealed) (Queries.ssCiphertext sealed))
  case mSigHeader of
    Just sig | Crypto.verifySignature secret (BSL.toStrict rawBody) (TE.encodeUtf8 sig) -> pure ()
    Just _  -> throwError err401 { errBody = "invalid X-Buckette-Signature" }
    Nothing -> throwError err401 { errBody = "missing X-Buckette-Signature: this channel accepts signed deliveries only" }

-- | Recognizes budgetz-core's Mode B verification challenge
-- from either signal it
-- sends -- the @X-Buckette-Event: verification.challenge@ header or the
-- body's own @"event":"verification.challenge"@ field -- and extracts the
-- token to echo. 'Nothing' means "not a challenge, deliver it normally",
-- which is also what a malformed or incomplete challenge-looking body
-- falls back to rather than being dropped.
challengeToken :: Maybe Text -> Value -> Maybe Text
challengeToken mEventHeader (Object o)
  | mEventHeader == Just "verification.challenge" || bodySaysChallenge =
      case KeyMap.lookup "challenge" o of
        Just (String t) -> Just t
        _               -> Nothing
  | otherwise = Nothing
  where
    bodySaysChallenge = KeyMap.lookup "event" o == Just (String "verification.challenge")
challengeToken _ _ = Nothing

pollHandler :: Env -> Either String ChannelId -> Maybe Text -> Maybe Int -> Handler PollResponse
pollHandler env ecid mAuth mMaxWaitSecs = do
  cid <- requireChannelId ecid
  mChannel <- liftIO (withDb env (Queries.getChannel cid))
  channel <- maybe (throwError noSuchChannel) pure mChannel
  case bearerToken mAuth of
    Just t | Crypto.channelTokenMatches (ciTokenHash channel) t -> pure ()
    _ -> throwError err401 { errBody = pollTokenRefusal }
  event <- liftIO (pollLoop env cid (waitMaxPolls mMaxWaitSecs))
  pure PollResponse { prEvent = event, prMetadata = ciMetadata channel }

-- | Extracts the token from an @Authorization: Bearer <token>@ header.
bearerToken :: Maybe Text -> Maybe ChannelToken
bearerToken mAuth = do
  raw <- mAuth
  ChannelToken <$> T.stripPrefix "Bearer " raw

-- | 500ms between polls, same cadence budgetz-core's own 'Wait' loops use
-- (its @waitMaxPolls@) -- not shared code since
-- these are separate deployables, but no reason to invent a different
-- number.
waitPollMicros :: Int
waitPollMicros = 500_000

-- | Clamped the same way budgetz-core clamps 'WaitConfig': at least one
-- poll, capped at 300s of total wait.
waitMaxPolls :: Maybe Int -> Int
waitMaxPolls mSecs =
  (min 300 (max 1 (fromMaybe 30 mSecs)) * 1_000_000) `div` waitPollMicros

-- | Polls the database every 500ms for the channel's oldest queued event,
-- same retry-until-budget-exhausted shape as budgetz-core's own
-- @pollConsume@ -- one DB round trip per attempt
-- rather than an in-process wait/notify, which is the deliberate cost of
-- moving channel state out of memory (see 'Notifier.DB.Queries.dequeueEvent').
pollLoop :: Env -> ChannelId -> Int -> IO (Maybe Value)
pollLoop env cid = go
  where
    dequeue = getCurrentTime >>= \now -> withDb env (Queries.dequeueEvent cid now)
    go 0 = dequeue
    go n = do
      mEvent <- dequeue
      case mEvent of
        Just _  -> pure mEvent
        Nothing -> threadDelay waitPollMicros >> go (n - 1)

-- | @GET \/ch\/:channelId\/sse@ -- same auth check as 'pollHandler', same
-- 'Queries.dequeueEvent' queue, but held open and streamed as
-- @text\/event-stream@ instead of polled with a wait budget. 'Raw' hands us
-- the bare 'Request' \/ response-sending continuation, so auth and the
-- channel lookup happen by hand here rather than via servant's
-- 'Header'\/'Capture' machinery -- which includes answering a malformed
-- channel id by hand, with the same 404 as an unknown one ('requireChannelId'
-- is the typed routes' version of the same rule).
sseHandler :: Env -> Either String ChannelId -> Application
sseHandler env ecid req sendResponse = do
  mChannel <- case ecid of
    Left _    -> pure Nothing
    Right cid -> fmap ((,) cid) <$> withDb env (Queries.getChannel cid)
  case mChannel of
    Nothing -> sendResponse (responseLBS status404 [] "no such channel")
    Just (cid, channel) -> case sseRequestToken req of
      Just t | Crypto.channelTokenMatches (ciTokenHash channel) t ->
        sendResponse $ responseStream status200 sseHeaders $ \sendChunk flush -> do
          flush
          sseLoop env cid sendChunk flush
      _ -> sendResponse (responseLBS status401 [] pollTokenRefusal)

-- | @Cache-Control@\/@X-Accel-Buffering@ are wai-extra's own documented
-- recommendation for event-stream responses behind a reverse proxy (see
-- @Network.Wai.EventSource@'s module header) -- not set by that module's
-- own 'Network.Wai.EventSource.eventSourceAppIO' convenience wrapper, which
-- is why this handler builds the 'responseStream' by hand instead of
-- calling it, reusing only 'ServerEvent'\/'eventToBuilder' from
-- 'Network.Wai.EventSource.EventStream'.
sseHeaders :: [(HeaderName, ByteString)]
sseHeaders =
  [ (hContentType, "text/event-stream")
  , ("Cache-Control", "no-cache")
  , ("X-Accel-Buffering", "no")
  ]

requestAuthHeader :: Request -> Maybe Text
requestAuthHeader req = TE.decodeUtf8 <$> lookup hAuthorization (requestHeaders req)

-- | The channel token for an SSE request: @Authorization: Bearer <token>@
-- as everywhere else, falling back to a @?token=@ query parameter.
--
-- The query parameter exists for exactly one caller: a browser. The
-- @EventSource@ constructor takes a URL and a @withCredentials@ flag and
-- has no way to set a request header at all, so a browser cannot present
-- the bearer form -- and the alternative, driving the stream by hand with
-- @fetch@ + @ReadableStream@, means hand-rolling SSE frame parsing and
-- reconnect-with-backoff that @EventSource@ gives for free.
--
-- Weighed against a token in a URL leaking into logs, @Referer@ and browser
-- history: this token authorizes draining one channel, carries no account
-- or tenant authority, and is already handed to the user in plaintext and
-- pasted into shell scripts (@scripts\/notifier-subscribe.sh@). The header
-- form is unchanged and still preferred -- it is tried first, and
-- 'pollHandler' deliberately did not gain the fallback, since nothing polls
-- from a browser.
--
-- Keeping the token out of custom headers has a second effect worth
-- knowing: an @EventSource@ request is then a plain GET with no custom
-- headers, which is a CORS /simple/ request and needs no preflight.
sseRequestToken :: Request -> Maybe ChannelToken
sseRequestToken req = bearerToken (requestAuthHeader req) <|> queryParamToken req

queryParamToken :: Request -> Maybe ChannelToken
queryParamToken req = do
  mValue <- lookup "token" (queryString req)
  value  <- mValue
  pure (ChannelToken (TE.decodeUtf8 value))

-- | Runs until the client disconnects (a 'sendChunk' on a closed connection
-- throws, unwinding out of this loop and back to warp). Same 500ms cadence
-- as 'pollLoop', but uncapped -- an SSE connection is meant to be held
-- open -- with a 15s-idle keepalive so intermediary proxies/load balancers
-- don't time out a connection that just has nothing queued yet.
--
-- A first keepalive fires immediately, before the first poll, rather than
-- waiting out the initial 15s: without it a client that opens the
-- connection and finds nothing queued has no way to tell "connected, and
-- confirmed the pipe is actually flowing bytes" from "connected, but a
-- stalled intermediary between here and there has gone quiet" -- both look
-- identical (an open socket, no error, no data) until either a real event
-- or the 15s-idle heartbeat eventually arrives. Sent as a named
-- @keepalive@ event rather than an SSE comment so a browser
-- @EventSource@ can actually observe it via @addEventListener@ -- comment
-- lines never reach JS callbacks at all, unlike a real event.
--
-- It carries a body (@{}@) on purpose: the SSE specification dispatches an
-- event only when its data buffer is non-empty, so a named event with no
-- @data:@ line is silently discarded by every browser and the listener
-- never fires. That was the bug where the Console sat on "Connecting"
-- until the first real notification. The event is
-- named, so an @onmessage@ handler (the unnamed type) never sees it and
-- existing clients are unaffected.
--
-- __An event leaves the channel only once it is known to have been
-- delivered__. A client that has closed its
-- end is noticed only when a write fails, and the first write after the
-- close still succeeds: it goes into the kernel's buffer, and the peer
-- answers it with a reset that only the /next/ write sees. The loop used
-- to delete an event and then write it, so the first event delivered after
-- a listener left (a reload, the Firehose's Disconnect, a CLI stopped) was
-- deleted, written into a dead connection, and lost. Now each tick:
--
-- 1. if batches written earlier are unconfirmed, write a probe (an SSE
--    comment line, which every client ignores); a batch is deleted
--    ('Queries.ackEvents') once 'confirmProbes' probes, each at least a
--    tick after the one before, went through after it;
-- 2. claim up to 'sseBatchSize' events ('Queries.claimEvents': other
--    readers skip them for 'Queries.claimLease'), write them, wait a tick.
--
-- When any write throws, every unconfirmed batch is released
-- ('Queries.releaseEvents') and the next reader gets it first. Two probes
-- rather than one cover an intermediary (a reverse proxy) that closes its
-- side only after failing to pass our batch on: the first probe then draws
-- the reset and the second fails. What this cannot see is a peer that
-- vanished without closing (a dropped network): writes keep succeeding
-- into the kernel's buffer until TCP gives up, and an event written then
-- is deleted as delivered. Only an acknowledgement from the client would
-- cover that.
--
-- If the release itself fails (the database is unreachable), the line
-- says so on stderr and the events come back when their claim runs out.
-- A duplicate is possible in one case: the client received a batch and
-- left before the probes confirmed it; the event is then handed out again
-- (at least once, never lost).
sseLoop :: Env -> ChannelId -> (Builder -> IO ()) -> IO () -> IO ()
sseLoop env cid sendChunk flush = do
  unconfirmed <- newIORef []
  (emit keepaliveEvent >> go unconfirmed (0 :: Int))
    `onException` releaseUnconfirmed unconfirmed
  where
    heartbeatEvery = 30 -- 30 * 500ms = 15s
    keepaliveEvent = ServerEvent (Just "keepalive") Nothing [byteString "{}"]
    go ref n = do
      confirmWritten ref
      claimed <- mask_ $ do
        now <- getCurrentTime
        evs <- withDb env (Queries.claimEvents cid now sseBatchSize)
        -- Recorded before the write, so a write that throws releases them.
        unless (null evs) $ modifyIORef' ref (<> [(confirmProbes, map Queries.ceId evs)])
        pure evs
      case claimed of
        [] | n >= heartbeatEvery -> emit keepaliveEvent >> go ref 0
           | otherwise -> threadDelay waitPollMicros >> go ref (n + 1)
        evs -> do
          send (foldMap (dataEvent . Queries.cePayload) evs)
          threadDelay waitPollMicros
          go ref 0
    -- One probe per tick while anything is unconfirmed; a batch whose last
    -- probe just went through is delivered.
    confirmWritten ref = do
      batches <- readIORef ref
      unless (null batches) $ do
        send probeLine
        let (delivered, waiting) = partition ((<= 1) . fst) batches
        now <- getCurrentTime
        withDb env (Queries.ackEvents cid now (concatMap snd delivered))
        writeIORef ref [(k - 1, ids) | (k, ids) <- waiting]
    releaseUnconfirmed ref = do
      ids <- concatMap snd <$> readIORef ref
      unless (null ids) $
        withDb env (Queries.releaseEvents ids) `catch` \(e :: SomeException) ->
          hPutStrLn stderr
            ( "notifier: could not release " <> show (length ids) <> " unconfirmed event(s) on channel "
                <> (let ChannelId u = cid in UUID.toString u) <> " after its stream ended: " <> displayException e
                <> " (they are handed out again when their claim runs out, "
                <> show Queries.claimLease <> ")" )
    send b = sendChunk b >> flush
    emit se = maybe (pure ()) send (eventToBuilder se)
    dataEvent v = fromMaybe mempty (eventToBuilder (ServerEvent Nothing Nothing [lazyByteString (Aeson.encode v)]))
    probeLine = byteString ":\n"

-- | Writes after a batch, each a tick apart, before the batch counts as
-- delivered; see 'sseLoop' for why two.
confirmProbes :: Int
confirmProbes = 2

-- | At most this many events per write: 100 a second per stream at the
-- loop's cadence, so a full channel ('Queries.channelQueueLimit') drains
-- in two seconds.
sseBatchSize :: Int
sseBatchSize = 100

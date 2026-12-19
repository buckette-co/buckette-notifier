-- | Forwarders and their outbox (migration 004). Raw SQL throughout: the outbox's claim
-- is an @UPDATE ... RETURNING@ that persistent's entity API cannot say, and
-- @events@ is a @text[]@, carried across the boundary as JSON text.
--
-- Every function runs inside the caller's 'Notifier.App.withDb', which is
-- one transaction.
module Notifier.DB.Forwarders
  ( Forwarder (..)
  , NewForwarder (..)
  , ForwarderPatch (..)
  , OutboxRow (..)
  , insertForwarder
  , listForwarders
  , getForwarder
  , patchForwarder
  , deleteForwarder
  , enabledForwardersOf
  , enqueueOutbox
  , claimDueRows
  , leaseSeconds
  , getForwardersByIds
  , deleteOutboxRows
  , rescheduleRow
  , releaseRows
  , pauseForwarder
  , recordSent
  , recordError
  , recordPermanentFailure
  , disableAfterFailures
  , recordTemplateFailure
  , recordTemplateWarning
  , lockThrottle
  , saveThrottle
  , pruneThrottles
  ) where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BSL
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Database.Persist.Sql
  ( PersistValue (..)
  , Single (..)
  , SqlPersistT
  , rawExecute
  , rawExecuteCount
  , rawSql
  )
import Notifier.DB.Queries (SealedSecret (..))
import Notifier.Forward.Throttle (Throttle (..))
import Notifier.Forward.Target (Target, targetFromText, targetToText)
import Notifier.Types (ChannelId (..))

-- | A forwarder as stored. 'fSealed' never leaves the notifier: the route
-- types in 'Notifier.Types' have no field for it.
data Forwarder = Forwarder
  { fId                  :: UUID
  , fChannelId           :: ChannelId
  , fTarget              :: Target
  , fLabel               :: Text
  , fEvents              :: [Text]
  , fSealed              :: SealedSecret
  , fSecretHint          :: Text
  , fEnabled             :: Bool
  , fDisabledReason      :: Maybe Text
  , fConsecutiveFailures :: Int
  , fPausedUntil         :: Maybe UTCTime
  , fCreatedAt           :: UTCTime
  , fLastOkAt            :: Maybe UTCTime
  , fLastErrorAt         :: Maybe UTCTime
  , fLastError           :: Maybe Text
  , fQueued              :: Int
    -- ^ Outbox rows waiting to be sent.
  , fTemplate            :: Maybe Text
    -- ^ The Tramaj template; 'Nothing' sends the built-in message.
  , fTemplateSetAt       :: Maybe UTCTime
  , fTemplateFailures    :: Int
    -- ^ Evaluations that fell back to the built-in message since
    -- 'fTemplateSetAt'.
  , fTemplateError       :: Maybe Text
  , fTemplateErrorAt     :: Maybe UTCTime
  , fMetadata            :: Value
    -- ^ control-plane's (@buckette\/console-url@); an object, never
    -- returned by a route.
  }

data NewForwarder = NewForwarder
  { nfChannelId :: ChannelId
  , nfTarget    :: Target
  , nfLabel     :: Text
  , nfEvents    :: [Text]
  , nfSealed    :: SealedSecret
  , nfHint      :: Text
  , nfTemplate  :: Maybe Text
  , nfMetadata  :: Value
  }

-- | 'Nothing' leaves a column as it is.
data ForwarderPatch = ForwarderPatch
  { fpLabel   :: Maybe Text
  , fpEvents  :: Maybe [Text]
  , fpEnabled :: Maybe Bool
  , fpSecret  :: Maybe (SealedSecret, Text)
    -- ^ A new credential, sealed, and its hint.
  , fpTemplate :: Maybe (Maybe Text)
    -- ^ @Just Nothing@ clears the template. Either way the template's
    -- failure count and last error are reset.
  , fpMetadata :: Maybe Value
    -- ^ Replaces the stored object.
  }

-- | One claimed outbox row.
data OutboxRow = OutboxRow
  { orId          :: UUID
  , orForwarderId :: UUID
  , orEvent       :: Text
  , orBody        :: Value
  , orAttempts    :: Int
  , orCreatedAt   :: UTCTime
  }

uuidParam :: UUID -> PersistValue
uuidParam = PersistText . UUID.toText

channelParam :: ChannelId -> PersistValue
channelParam (ChannelId u) = uuidParam u

eventsParam :: [Text] -> PersistValue
eventsParam = PersistText . jsonText

jsonText :: Aeson.ToJSON a => a -> Text
jsonText = TE.decodeUtf8Lenient . BSL.toStrict . Aeson.encode

-- | @text[]@ from a JSON array bound as text.
eventsSql :: Text
eventsSql = "ARRAY(SELECT jsonb_array_elements_text(?::jsonb))"

forwarderColumns :: Text
forwarderColumns =
  "f.id::text, f.channel_id::text, f.target, f.label, array_to_json(f.events)::text, \
  \f.secret_enc, f.secret_nonce, f.secret_hint, \
  \f.enabled, f.disabled_reason, f.consecutive_failures, f.paused_until, f.created_at, \
  \f.last_ok_at, f.last_error_at, f.last_error, \
  \(SELECT count(*) FROM forward_outbox o WHERE o.forwarder_id = f.id)::bigint, \
  \f.template, f.template_set_at, f.template_failures, f.template_error, f.template_error_at, f.metadata::text"

type ForwarderTuple =
  ( (Single Text, Single Text, Single Text, Single Text, Single Text, Single ByteString, Single ByteString, Single Text)
  , (Single Bool, Single (Maybe Text), Single Int, Single (Maybe UTCTime), Single UTCTime)
  , (Single (Maybe UTCTime), Single (Maybe UTCTime), Single (Maybe Text), Single Int)
  , (Single (Maybe Text), Single (Maybe UTCTime), Single Int, Single (Maybe Text), Single (Maybe UTCTime), Single Text)
  )

toForwarder :: ForwarderTuple -> Maybe Forwarder
toForwarder
  ( (Single fid, Single cid, Single target, Single label, Single events, Single enc, Single nonce, Single hint)
  , (Single enabled, Single reason, Single failures, Single paused, Single created)
  , (Single okAt, Single errAt, Single err, Single queued)
  , (Single tpl, Single tplAt, Single tplFailures, Single tplErr, Single tplErrAt, Single meta)
  ) = do
    fidU <- UUID.fromText fid
    cidU <- UUID.fromText cid
    t <- targetFromText target
    pure Forwarder
      { fId = fidU
      , fChannelId = ChannelId cidU
      , fTarget = t
      , fLabel = label
      , fEvents = fromMaybe [] (Aeson.decodeStrict (TE.encodeUtf8 events))
      , fSealed = SealedSecret { ssCiphertext = enc, ssNonce = nonce }
      , fSecretHint = hint
      , fEnabled = enabled
      , fDisabledReason = reason
      , fConsecutiveFailures = failures
      , fPausedUntil = paused
      , fCreatedAt = created
      , fLastOkAt = okAt
      , fLastErrorAt = errAt
      , fLastError = err
      , fQueued = queued
      , fTemplate = tpl
      , fTemplateSetAt = tplAt
      , fTemplateFailures = tplFailures
      , fTemplateError = tplErr
      , fTemplateErrorAt = tplErrAt
      , fMetadata = fromMaybe (Aeson.object []) (Aeson.decodeStrict (TE.encodeUtf8 meta))
      }

selectForwarders :: MonadIO m => Text -> [PersistValue] -> SqlPersistT m [Forwarder]
selectForwarders whereClause params =
  mapMaybe toForwarder <$> rawSql
    ("SELECT " <> forwarderColumns <> " FROM forwarders f WHERE " <> whereClause <> " ORDER BY f.created_at, f.id")
    params

insertForwarder :: MonadIO m => NewForwarder -> SqlPersistT m (Maybe Forwarder)
insertForwarder nf = do
  ids <- rawSql
    ("INSERT INTO forwarders (channel_id, target, label, events, secret_enc, secret_nonce, secret_hint, \
     \template, template_set_at, metadata) \
     \VALUES (?::uuid, ?, ?, " <> eventsSql <> ", ?, ?, ?, ?, CASE WHEN ? THEN now() END, ?::jsonb) RETURNING id::text")
    [ channelParam (nfChannelId nf)
    , PersistText (targetToText (nfTarget nf))
    , PersistText (nfLabel nf)
    , eventsParam (nfEvents nf)
    , PersistByteString (ssCiphertext (nfSealed nf))
    , PersistByteString (ssNonce (nfSealed nf))
    , PersistText (nfHint nf)
    , maybe PersistNull PersistText (nfTemplate nf)
    , PersistBool (isJust (nfTemplate nf))
    , PersistText (jsonText (nfMetadata nf))
    ]
  case ids of
    [Single fid] | Just u <- UUID.fromText fid -> getForwarder (nfChannelId nf) u
    _ -> pure Nothing

listForwarders :: MonadIO m => ChannelId -> SqlPersistT m [Forwarder]
listForwarders cid = selectForwarders "f.channel_id = ?::uuid" [channelParam cid]

-- | A forwarder of this channel; one of another channel is 'Nothing'.
getForwarder :: MonadIO m => ChannelId -> UUID -> SqlPersistT m (Maybe Forwarder)
getForwarder cid fid =
  safeHead <$> selectForwarders "f.channel_id = ?::uuid AND f.id = ?::uuid" [channelParam cid, uuidParam fid]

getForwardersByIds :: MonadIO m => [UUID] -> SqlPersistT m [Forwarder]
getForwardersByIds [] = pure []
getForwardersByIds fids =
  selectForwarders "f.id = ANY (ARRAY(SELECT jsonb_array_elements_text(?::jsonb))::uuid[])"
    [PersistText (jsonText (map UUID.toText fids))]

-- | Applies a patch. Enabling a forwarder clears what disabled it (the
-- reason, the failure count and any pause); disabling one drops its queued
-- rows, which are notifications about a past that nobody will now see.
patchForwarder :: MonadIO m => ChannelId -> UUID -> ForwarderPatch -> SqlPersistT m (Maybe Forwarder)
patchForwarder cid fid p = do
  existing <- getForwarder cid fid
  case existing of
    Nothing -> pure Nothing
    Just _ -> do
      let key = [uuidParam fid]
      mapM_ (\l -> rawExecute "UPDATE forwarders SET label = ? WHERE id = ?::uuid" (PersistText l : key)) (fpLabel p)
      mapM_ (\evs -> rawExecute ("UPDATE forwarders SET events = " <> eventsSql <> " WHERE id = ?::uuid") (eventsParam evs : key)) (fpEvents p)
      mapM_ (\(sealed, hint) -> rawExecute
              "UPDATE forwarders SET secret_enc = ?, secret_nonce = ?, secret_hint = ? WHERE id = ?::uuid"
              (PersistByteString (ssCiphertext sealed) : PersistByteString (ssNonce sealed) : PersistText hint : key))
            (fpSecret p)
      mapM_ (\tpl -> rawExecute
              "UPDATE forwarders SET template = ?, template_set_at = now(), template_failures = 0, \
              \template_error = NULL, template_error_at = NULL WHERE id = ?::uuid"
              (maybe PersistNull PersistText tpl : key))
            (fpTemplate p)
      mapM_ (\m -> rawExecute "UPDATE forwarders SET metadata = ?::jsonb WHERE id = ?::uuid" (PersistText (jsonText m) : key))
            (fpMetadata p)
      case fpEnabled p of
        Just True -> rawExecute
          "UPDATE forwarders SET enabled = true, disabled_reason = NULL, consecutive_failures = 0, paused_until = NULL \
          \WHERE id = ?::uuid" key
        Just False -> do
          rawExecute "UPDATE forwarders SET enabled = false WHERE id = ?::uuid" key
          rawExecute "DELETE FROM forward_outbox WHERE forwarder_id = ?::uuid" key
        Nothing -> pure ()
      getForwarder cid fid

deleteForwarder :: MonadIO m => ChannelId -> UUID -> SqlPersistT m Bool
deleteForwarder cid fid =
  (> 0) <$> rawExecuteCount
    "DELETE FROM forwarders WHERE channel_id = ?::uuid AND id = ?::uuid"
    [channelParam cid, uuidParam fid]

enabledForwardersOf :: MonadIO m => ChannelId -> SqlPersistT m [Forwarder]
enabledForwardersOf cid = selectForwarders "f.channel_id = ?::uuid AND f.enabled" [channelParam cid]

-- | Queues one rendered message. A forwarder paused by a 429 holds new rows
-- until the pause ends, like the ones already queued.
enqueueOutbox :: MonadIO m => UUID -> Text -> Value -> Maybe Text -> SqlPersistT m ()
enqueueOutbox fid ev body dedup =
  rawExecute
    "INSERT INTO forward_outbox (forwarder_id, event, body, dedup_key, next_attempt_at) \
    \SELECT ?::uuid, ?, ?::jsonb, ?, greatest(now(), coalesce(f.paused_until, now())) \
    \FROM forwarders f WHERE f.id = ?::uuid"
    [uuidParam fid, PersistText ev, PersistText (jsonText body), maybe PersistNull PersistText dedup, uuidParam fid]

-- | How long a claim holds its rows. A worker iteration sends at most a few
-- messages per forwarder, a second apart, each under a 10s timeout, and
-- stops a forwarder at its first retryable failure, so it stays well inside.
leaseSeconds :: Int
leaseSeconds = 60

-- | Claims up to @limit@ due rows, writing the lease in the selecting
-- statement: a second process
-- running the same statement skips the locked rows and, once committed,
-- sees the lease. Only rows of enabled, unpaused forwarders that have no
-- row leased right now, so one forwarder is sent to by one process at a
-- time and its messages keep their order.
claimDueRows :: MonadIO m => Int -> SqlPersistT m [OutboxRow]
claimDueRows limit = do
  rows <- rawSql
    "UPDATE forward_outbox o SET leased_until = now() + ? * interval '1 second' \
    \WHERE o.id IN ( \
    \  SELECT c.id FROM forward_outbox c JOIN forwarders f ON f.id = c.forwarder_id \
    \  WHERE f.enabled \
    \    AND (f.paused_until IS NULL OR f.paused_until <= now()) \
    \    AND c.next_attempt_at <= now() \
    \    AND (c.leased_until IS NULL OR c.leased_until < now()) \
    \    AND NOT EXISTS (SELECT 1 FROM forward_outbox l \
    \                    WHERE l.forwarder_id = c.forwarder_id AND l.leased_until >= now()) \
    \  ORDER BY c.next_attempt_at, c.created_at, c.id \
    \  LIMIT ? FOR UPDATE OF c SKIP LOCKED) \
    \RETURNING o.id::text, o.forwarder_id::text, o.event, o.body::text, o.attempts, o.created_at"
    [PersistInt64 (fromIntegral leaseSeconds), PersistInt64 (fromIntegral limit)]
  pure (mapMaybe toRow rows)
  where
    toRow (Single rid, Single fid, Single ev, Single body, Single attempts, Single created) = do
      ridU <- UUID.fromText rid
      fidU <- UUID.fromText fid
      bodyV <- Aeson.decodeStrict (TE.encodeUtf8 body)
      pure OutboxRow
        { orId = ridU, orForwarderId = fidU, orEvent = ev, orBody = bodyV
        , orAttempts = attempts, orCreatedAt = created }

deleteOutboxRows :: MonadIO m => [UUID] -> SqlPersistT m ()
deleteOutboxRows [] = pure ()
deleteOutboxRows rids =
  rawExecute
    "DELETE FROM forward_outbox WHERE id = ANY (ARRAY(SELECT jsonb_array_elements_text(?::jsonb))::uuid[])"
    [PersistText (jsonText (map UUID.toText rids))]

-- | A failed attempt: one more attempt counted, the next one at @at@.
rescheduleRow :: MonadIO m => UUID -> UTCTime -> SqlPersistT m ()
rescheduleRow rid at =
  rawExecute
    "UPDATE forward_outbox SET attempts = attempts + 1, next_attempt_at = ?, leased_until = NULL WHERE id = ?::uuid"
    [PersistUTCTime at, uuidParam rid]

-- | Rows claimed and not attempted: given back, due no earlier than @at@,
-- with no attempt counted.
releaseRows :: MonadIO m => [UUID] -> UTCTime -> SqlPersistT m ()
releaseRows [] _ = pure ()
releaseRows rids at =
  rawExecute
    "UPDATE forward_outbox SET leased_until = NULL, next_attempt_at = greatest(next_attempt_at, ?) \
    \WHERE id = ANY (ARRAY(SELECT jsonb_array_elements_text(?::jsonb))::uuid[])"
    [PersistUTCTime at, PersistText (jsonText (map UUID.toText rids))]

-- | A 429: nothing of this forwarder is sent before @until@, queued or not.
pauseForwarder :: MonadIO m => UUID -> UTCTime -> SqlPersistT m ()
pauseForwarder fid until' = do
  rawExecute
    "UPDATE forwarders SET paused_until = greatest(coalesce(paused_until, ?), ?) WHERE id = ?::uuid"
    [PersistUTCTime until', PersistUTCTime until', uuidParam fid]
  rawExecute
    "UPDATE forward_outbox SET next_attempt_at = greatest(next_attempt_at, ?) WHERE forwarder_id = ?::uuid"
    [PersistUTCTime until', uuidParam fid]

recordSent :: MonadIO m => UUID -> UTCTime -> SqlPersistT m ()
recordSent fid now =
  rawExecute
    "UPDATE forwarders SET last_ok_at = ?, consecutive_failures = 0 WHERE id = ?::uuid"
    [PersistUTCTime now, uuidParam fid]

-- | A failure that is not the forwarder's fault, or not yet: shown, and
-- counted nowhere.
recordError :: MonadIO m => UUID -> UTCTime -> Text -> SqlPersistT m ()
recordError fid now err =
  rawExecute
    "UPDATE forwarders SET last_error_at = ?, last_error = ? WHERE id = ?::uuid"
    [PersistUTCTime now, PersistText (T.take 500 err), uuidParam fid]

-- | The target refused for good (a 4xx other than 429). Returns the count
-- of such refusals in a row, this one included.
recordPermanentFailure :: MonadIO m => UUID -> UTCTime -> Text -> SqlPersistT m Int
recordPermanentFailure fid now err = do
  rows <- rawSql
    "UPDATE forwarders SET last_error_at = ?, last_error = ?, consecutive_failures = consecutive_failures + 1 \
    \WHERE id = ?::uuid RETURNING consecutive_failures"
    [PersistUTCTime now, PersistText (T.take 500 err), uuidParam fid]
  pure (case rows of
    [Single n] -> n
    _          -> 0)

-- | The worker gives up on a forwarder: disabled, with the reason, and its
-- queue dropped.
disableAfterFailures :: MonadIO m => UUID -> Text -> SqlPersistT m ()
disableAfterFailures fid reason = do
  rawExecute
    "UPDATE forwarders SET enabled = false, disabled_reason = ? WHERE id = ?::uuid"
    [PersistText reason, uuidParam fid]
  void (rawExecuteCount "DELETE FROM forward_outbox WHERE forwarder_id = ?::uuid" [uuidParam fid])

-- | A template evaluation fell back to the built-in message: the error (cut
-- to 500 characters), its time, and one more failure since the template
-- was set. Never touches 'fConsecutiveFailures', which is the target's.
recordTemplateFailure :: MonadIO m => UUID -> UTCTime -> Text -> SqlPersistT m ()
recordTemplateFailure fid now err =
  rawExecute
    "UPDATE forwarders SET template_error = ?, template_error_at = ?, template_failures = template_failures + 1 \
    \WHERE id = ?::uuid"
    [PersistText (T.take 500 err), PersistUTCTime now, uuidParam fid]

-- | The template's message was sent, but something in it was dropped (a
-- link): recorded like a failure, without counting one.
recordTemplateWarning :: MonadIO m => UUID -> UTCTime -> Text -> SqlPersistT m ()
recordTemplateWarning fid now warning =
  rawExecute
    "UPDATE forwarders SET template_error = ?, template_error_at = ? WHERE id = ?::uuid"
    [PersistText (T.take 500 warning), PersistUTCTime now, uuidParam fid]

safeHead :: [a] -> Maybe a
safeHead (x : _) = Just x
safeHead []      = Nothing

-- ─── The throttle on repeats (Notifier.Forward.Throttle) ────────────────────

-- | The throttle's state for one forwarder, bucket and event, locked for
-- the rest of the delivery's transaction. The row is created first (empty)
-- when there is none, so two deliveries for the same key queue behind one
-- another rather than both reading "nothing yet" and both posting.
-- 'Nothing' for a key never posted to.
lockThrottle :: MonadIO m => UUID -> Text -> Text -> SqlPersistT m (Maybe Throttle)
lockThrottle fid bucket ev = do
  rawExecute
    "INSERT INTO forward_throttle (forwarder_id, bucket_id, event) VALUES (?::uuid, ?, ?) \
    \ON CONFLICT (forwarder_id, bucket_id, event) DO NOTHING"
    [uuidParam fid, PersistText bucket, PersistText ev]
  rows <- rawSql
    "SELECT sent, last_sent_at, last_seen_at, held, held_since FROM forward_throttle \
    \WHERE forwarder_id = ?::uuid AND bucket_id = ? AND event = ? FOR UPDATE"
    [uuidParam fid, PersistText bucket, PersistText ev]
  pure $ case rows of
    [(Single sent, Single (Just lastSent), Single (Just lastSeen), Single held, Single since)] ->
      Just Throttle {thSent = sent, thLastSent = lastSent, thLastSeen = lastSeen, thHeld = held, thHeldSince = since}
    _ -> Nothing

-- | Writes the state 'Notifier.Forward.Throttle.decide' returned, on the
-- row 'lockThrottle' locked.
saveThrottle :: MonadIO m => UUID -> Text -> Text -> Throttle -> SqlPersistT m ()
saveThrottle fid bucket ev t =
  rawExecute
    "UPDATE forward_throttle SET sent = ?, last_sent_at = ?, last_seen_at = ?, held = ?, held_since = ? \
    \WHERE forwarder_id = ?::uuid AND bucket_id = ? AND event = ?"
    [ PersistInt64 (fromIntegral (thSent t)), PersistUTCTime (thLastSent t), PersistUTCTime (thLastSeen t)
    , PersistInt64 (fromIntegral (thHeld t)), maybe PersistNull PersistUTCTime (thHeldSince t)
    , uuidParam fid, PersistText bucket, PersistText ev ]

-- | Deletes the states last touched before this instant; the count of rows
-- deleted.
pruneThrottles :: MonadIO m => UTCTime -> SqlPersistT m Int
pruneThrottles before =
  fromIntegral <$> rawExecuteCount
    "DELETE FROM forward_throttle WHERE coalesce(last_seen_at, created_at) < ?"
    [PersistUTCTime before]

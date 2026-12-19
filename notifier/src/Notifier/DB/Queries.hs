module Notifier.DB.Queries
  ( ChannelInfo (..)
  , ChannelDiag (..)
  , SealedSecret (..)
  , insertChannel
  , getChannel
  , enqueueEvent
  , dequeueEvent
  , ClaimedEvent (..)
  , claimEvents
  , claimLease
  , ackEvents
  , releaseEvents
  , channelQueueLimit
  , touchNotified
  , touchFetched
  , listChannelDiagnostics
  , deleteChannel
  , getPgTableUsage
  , pgTableUsageSql
  , pgDatabaseInfoSql
  ) where

import Control.Monad.IO.Class (MonadIO)
import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.UUID qualified as UUID
import Database.Persist (Entity (..), delete, deleteWhere, get, insert_, insertKey, updateWhere, (<-.), (=.))
import Database.Persist.Sql
  ( PersistValue (PersistInt64, PersistText, PersistUTCTime)
  , Single (..)
  , SqlPersistT
  , rawExecute
  , rawSql
  )
import Notifier.Crypto (hashChannelToken)
import Notifier.DB.Schema
import Notifier.Types
  ( ChannelId (..)
  , ChannelKind (..)
  , channelKindFromText
  , channelKindToText
  , ChannelToken (..)
  , PgDatabaseInfo (..)
  , PgTableUsageLine (..)
  )

data ChannelInfo = ChannelInfo
  { ciTokenHash :: ByteString
    -- ^ SHA-256 of the token; checked with 'Notifier.Crypto.channelTokenMatches'.
  , ciKind     :: ChannelKind
  , ciMetadata :: Maybe Value
  , ciSecret   :: Maybe SealedSecret
    -- ^ 'Nothing' for a channel that takes unsigned deliveries.
  }

-- | A channel's signing secret as stored: encrypted, opened only by
-- 'Notifier.Crypto.decryptSecret' at delivery time.
data SealedSecret = SealedSecret
  { ssCiphertext :: ByteString
    -- ^ Ciphertext followed by the 16-byte GCM tag.
  , ssNonce      :: ByteString
  }

sealedSecretOf :: ChannelRow -> Maybe SealedSecret
sealedSecretOf row = SealedSecret <$> channelRowSecretEnc row <*> channelRowSecretNonce row

-- | Backlog (ep): one row of the admin staleness diagnostic. 'cdCreatedAt'
-- stands in for "last used" on a channel neither timestamp has touched
-- yet -- a freshly-registered channel is exactly as stale as its own age,
-- not infinitely stale.
data ChannelDiag = ChannelDiag
  { cdId             :: ChannelId
  , cdKind           :: ChannelKind
  , cdCreatedAt      :: UTCTime
  , cdLastNotifiedAt :: Maybe UTCTime
  , cdLastFetchedAt  :: Maybe UTCTime
  , cdSigned         :: Bool
  }

-- | Total: a 'ChannelId' already is a UUID (see 'Notifier.Types.ChannelId'),
-- so nothing here can fail on an id that came in from a request path.
channelKey :: ChannelId -> Key ChannelRow
channelKey (ChannelId uuid) = ChannelRowKey uuid

-- | The id as the text the raw statements below bind to a @?::uuid@
-- placeholder.
channelIdParam :: ChannelId -> PersistValue
channelIdParam (ChannelId uuid) = PersistText (UUID.toText uuid)

-- | What a new channel's row stores: @"buckette"@ since 2026-10-05.
kindToText :: ChannelKind -> Text
kindToText = channelKindToText

-- | Reads a row written before or after the rename (@"budgetz"@ or
-- @"buckette"@). Rows are not rewritten. An unknown value reads as
-- 'KindNone', as it always did, which is why a notifier built before the
-- rename must not be put back in front of rows this one wrote: it would
-- queue their challenges instead of echoing them.
textToKind :: Text -> ChannelKind
textToKind = fromMaybe KindNone . channelKindFromText

insertChannel :: MonadIO m => ChannelId -> ChannelToken -> ChannelKind -> Maybe Value -> Maybe SealedSecret -> UTCTime -> SqlPersistT m ()
insertChannel cid token kind metadata mSecret now =
  insertKey (channelKey cid) ChannelRow
    { channelRowTokenHash      = hashChannelToken token
    , channelRowKind           = kindToText kind
    , channelRowMetadata       = metadata
    , channelRowCreatedAt      = now
    , channelRowLastNotifiedAt = Nothing
    , channelRowLastFetchedAt  = Nothing
    , channelRowSecretEnc      = ssCiphertext <$> mSecret
    , channelRowSecretNonce    = ssNonce <$> mSecret
    }

getChannel :: MonadIO m => ChannelId -> SqlPersistT m (Maybe ChannelInfo)
getChannel cid = fmap toInfo <$> get (channelKey cid)
  where
    toInfo row = ChannelInfo
      { ciTokenHash = channelRowTokenHash row
      , ciKind     = textToKind (channelRowKind row)
      , ciMetadata = channelRowMetadata row
      , ciSecret   = sealedSecretOf row
      }

-- | How many events a single channel may hold. Past this, 'enqueueEvent'
-- drops the oldest -- the queue is a ring buffer of the most recent
-- 'channelQueueLimit' events, not an unbounded log.
--
-- This bound is the only thing that ever removes an event nobody drained.
-- The notifier has no scheduler (see 'Notifier.DB.Pool') and
-- @channel_events@ has no retention sweep, so without it a channel whose
-- holder went away -- a closed browser tab, an abandoned CLI -- grows
-- forever. Nothing releases a channel today either, so an unbounded queue
-- on a leaked channel is unbounded storage.
--
-- 200 is chosen to be comfortably more than a live feed displays while
-- staying small enough that drain order stops being observable in practice:
-- a reconnecting consumer drains the whole backlog in one burst rather than
-- working through history, which is why the drain stayed FIFO rather than
-- flipping to newest-first once the bound exists.
channelQueueLimit :: Int
channelQueueLimit = 200

-- | Appends an event, then trims the channel back to 'channelQueueLimit' by
-- dropping its oldest rows.
--
-- The trim is deliberately in the same statement sequence as the insert:
-- one @withDb@ is one transaction ('Notifier.App.withDb'), so the queue is
-- never observably over its bound, and no sweep has to exist to enforce it.
-- Ordering matches 'dequeueEvent' exactly, @(created_at, id)@, so "the
-- oldest rows" means the same thing to the trim as to the drain -- with a
-- bare @created_at@ the two could disagree about ties and drop an event the
-- drain was about to hand out.
enqueueEvent :: MonadIO m => ChannelId -> Value -> UTCTime -> SqlPersistT m ()
enqueueEvent cid payload now = do
  insert_ ChannelEventRow
    { channelEventRowChannelId = channelKey cid
    , channelEventRowPayload   = payload
    , channelEventRowCreatedAt = now
    , channelEventRowClaimedUntil = Nothing
    }
  rawExecute
    "DELETE FROM channel_events WHERE id IN ( \
    \  SELECT id FROM channel_events WHERE channel_id = ?::uuid \
    \  ORDER BY created_at DESC, id DESC OFFSET ? \
    \)"
    [channelIdParam cid, PersistInt64 (fromIntegral channelQueueLimit)]
  touchNotified cid now

-- | Backlog (ep): records the most recent real delivery -- called from
-- 'enqueueEvent' only, so a 'Notifier.Types.KindBudgetz' challenge
-- intercepted before it ever reaches the queue (see
-- 'Notifier.API.Handlers.deliverHandler') does not count as "notified".
touchNotified :: MonadIO m => ChannelId -> UTCTime -> SqlPersistT m ()
touchNotified cid now =
  rawExecute
    "UPDATE channels SET last_notified_at = ? WHERE id = ?::uuid"
    [PersistUTCTime now, channelIdParam cid]

-- | Backlog (ep): records a successful drain -- called only when
-- 'dequeueEvent' actually hands back an event, from both the poll and SSE
-- paths, so a wait-budget timeout with nothing queued leaves this
-- untouched.
touchFetched :: MonadIO m => ChannelId -> UTCTime -> SqlPersistT m ()
touchFetched cid now =
  rawExecute
    "UPDATE channels SET last_fetched_at = ? WHERE id = ?::uuid"
    [PersistUTCTime now, channelIdParam cid]

-- | Locks and removes the oldest queued event for a channel, atomically,
-- so two concurrent pollers on the same channel can never both drain the
-- same event -- same @FOR UPDATE ... SKIP LOCKED@ idiom budgetz-core's own
-- scheduler sweeps use, applied here
-- to a one-row "queue pop" instead of a sweep batch.
--
-- Oldest-first (FIFO), so events reach a consumer in causal order --
-- @bucket.consumed@ before the @bucket.depleted@ it caused. The @id@
-- tiebreak makes that a total order rather than leaving same-timestamp
-- events to the planner, and is the same ordering 'enqueueEvent' trims by.
--
-- An event an SSE stream has claimed ('claimEvents') is skipped until its
-- claim runs out, so a poll does not hand out what a stream is about to
-- confirm. This is the poll's path only: a poll answers through servant,
-- which gives the handler no way to learn whether the response reached the
-- caller, so the event is still deleted before it is answered.
dequeueEvent :: MonadIO m => ChannelId -> UTCTime -> SqlPersistT m (Maybe Value)
dequeueEvent cid now = do
  rows <- rawSql
    "SELECT ?? FROM channel_events WHERE channel_id = ?::uuid \
    \AND (claimed_until IS NULL OR claimed_until <= ?) \
    \ORDER BY created_at, id LIMIT 1 FOR UPDATE SKIP LOCKED"
    [channelIdParam cid, PersistUTCTime now]
  case rows of
    []                    -> pure Nothing
    (Entity eid row : _) -> do
      delete eid
      touchFetched cid now
      pure (Just (channelEventRowPayload row))

-- | An event an SSE stream has claimed: its row id, to delete or release
-- it later, and its payload, to write.
data ClaimedEvent = ClaimedEvent
  { ceId      :: ChannelEventRowId
  , cePayload :: Value
  }

-- | How long a stream's claim holds when nothing ends it. A stream clears
-- its claim itself, by deleting the events once they are delivered
-- ('ackEvents') or by releasing them when a write fails
-- ('releaseEvents'), about a second after claiming; the lease only
-- matters when the process died in between, and then the events are
-- handed out again (at least once, never lost) after it. Longer than a
-- write to a slow client can block, so a live stream's claim is not taken
-- from it.
claimLease :: NominalDiffTime
claimLease = 60

-- | Claims up to @n@ of the channel's oldest unclaimed events for the
-- stream that will write them, in 'dequeueEvent''s order and with its
-- @FOR UPDATE SKIP LOCKED@, so two streams on one channel never claim the
-- same event. Nothing is deleted: that waits for 'ackEvents'.
claimEvents :: MonadIO m => ChannelId -> UTCTime -> Int -> SqlPersistT m [ClaimedEvent]
claimEvents cid now n = do
  rows <- rawSql
    "SELECT ?? FROM channel_events WHERE channel_id = ?::uuid \
    \AND (claimed_until IS NULL OR claimed_until <= ?) \
    \ORDER BY created_at, id LIMIT ? FOR UPDATE SKIP LOCKED"
    [channelIdParam cid, PersistUTCTime now, PersistInt64 (fromIntegral n)]
  let ids = [eid | Entity eid _ <- rows]
  if null ids
    then pure []
    else do
      updateWhere [ChannelEventRowId <-. ids] [ChannelEventRowClaimedUntil =. Just (addUTCTime claimLease now)]
      pure [ClaimedEvent eid (channelEventRowPayload row) | Entity eid row <- rows]

-- | The claimed events reached the client: delete them, and record the
-- drain ('touchFetched'). Deletes whether or not the claim ran out in
-- between, since the event was delivered either way.
ackEvents :: MonadIO m => ChannelId -> UTCTime -> [ChannelEventRowId] -> SqlPersistT m ()
ackEvents _ _ [] = pure ()
ackEvents cid now ids = do
  deleteWhere [ChannelEventRowId <-. ids]
  touchFetched cid now

-- | A write of the claimed events failed: put them back, so the next
-- reader gets them first. Releases only what is still there (the trim in
-- 'enqueueEvent' may have dropped some meanwhile).
releaseEvents :: MonadIO m => [ChannelEventRowId] -> SqlPersistT m ()
releaseEvents [] = pure ()
releaseEvents ids = updateWhere [ChannelEventRowId <-. ids] [ChannelEventRowClaimedUntil =. Nothing]

-- | Backlog (ep): every channel, oldest-used-first (i.e. most stale
-- first) -- staleness is @greatest(created_at, last_notified_at,
-- last_fetched_at)@, ascending, so a channel with real recent activity on
-- either side sorts as fresh even if the other side has never fired.
listChannelDiagnostics :: MonadIO m => SqlPersistT m [ChannelDiag]
listChannelDiagnostics = map toDiag <$> rawSql
  "SELECT ?? FROM channels \
  \ORDER BY greatest(created_at, coalesce(last_notified_at, created_at), coalesce(last_fetched_at, created_at)) ASC"
  []
  where
    toDiag (Entity (ChannelRowKey uuid) row) = ChannelDiag
      { cdId             = ChannelId uuid
      , cdKind           = textToKind (channelRowKind row)
      , cdCreatedAt      = channelRowCreatedAt row
      , cdLastNotifiedAt = channelRowLastNotifiedAt row
      , cdLastFetchedAt  = channelRowLastFetchedAt row
      , cdSigned         = isJust (sealedSecretOf row)
      }

-- | The manual, push-shaped half of "releasing a channel"
-- (the sweep-shaped half is deferred). Deleting the
-- 'ChannelRow' cascades to every queued 'ChannelEventRow' for it via the
-- @ON DELETE CASCADE@ on @channel_events.channel_id@ (migration
-- @001_channels.sql@), so there is nothing else to clean up here. Returns
-- whether a row existed, so 'Notifier.API.Handlers.deleteChannelHandler'
-- can tell a real deletion from a no-op 404.
deleteChannel :: MonadIO m => ChannelId -> SqlPersistT m Bool
deleteChannel cid = do
  mRow <- get (channelKey cid)
  case mRow of
    Nothing -> pure False
    Just _  -> delete (channelKey cid) >> pure True

-- ─── Diagnostics: pg-table-usage ─────────────────────────────────────────────

-- | Per-table rows and bytes of the notifier's own database, as Postgres
-- accounts for them: the query behind
-- @GET \/admin\/diagnostics\/pg-table-usage@.
--
-- __This literal is a byte-for-byte copy of budgetz-core's__
-- @pgTableUsageSql@, whose comment is the reference for
-- what it reads, what it costs and which locks it takes. In short: it is
-- generic to Postgres, names no table and takes no parameter; rows come from
-- the statistics system and @pg_class.reltuples@, bytes from
-- @pg_table_size@ and @pg_indexes_size@ (a @stat()@ per file, no page is
-- read, nothing is counted); and each size function takes @ACCESS SHARE@ on
-- its relation and releases it before returning.
--
-- Do not edit it here. Change core's first and carry the change over;
-- @scripts\/check-pg-table-usage-sql.py@ compares the copies and fails when
-- they differ. A copy rather than a shared module because the services have
-- no library in common, and adding one means an edit to every @.cabal@ file.
pgTableUsageSql :: Text
pgTableUsageSql =
  "SELECT n.nspname::text, \
  \       r.relname::text, \
  \       (r.relkind = 'p'), \
  \       (count(*) FILTER (WHERE c.relispartition AND c.relkind <> 'p'))::bigint, \
  \       COALESCE(sum(pg_stat_get_live_tuples(c.oid)) FILTER (WHERE c.relkind <> 'p'), 0)::bigint, \
  \       COALESCE(sum(pg_stat_get_dead_tuples(c.oid)) FILTER (WHERE c.relkind <> 'p'), 0)::bigint, \
  \       (sum(c.reltuples) FILTER (WHERE c.relkind <> 'p' AND c.reltuples >= 0))::bigint, \
  \       COALESCE(sum(pg_table_size(c.oid)) FILTER (WHERE c.relkind <> 'p'), 0)::bigint, \
  \       COALESCE(sum(pg_indexes_size(c.oid)) FILTER (WHERE c.relkind <> 'p'), 0)::bigint, \
  \       max(GREATEST(pg_stat_get_last_vacuum_time(c.oid), pg_stat_get_last_autovacuum_time(c.oid))), \
  \       max(GREATEST(pg_stat_get_last_analyze_time(c.oid), pg_stat_get_last_autoanalyze_time(c.oid))) \
  \FROM pg_class c \
  \JOIN pg_class r ON r.oid = CASE WHEN c.relispartition THEN pg_partition_root(c.oid) ELSE c.oid END \
  \JOIN pg_namespace n ON n.oid = r.relnamespace \
  \WHERE c.relkind IN ('r', 'p', 'm') \
  \  AND c.relpersistence <> 't' \
  \  AND n.nspname NOT IN ('pg_catalog', 'information_schema') \
  \  AND n.nspname !~ '^pg_(toast|temp)' \
  \GROUP BY n.nspname, r.relname, r.relkind \
  \ORDER BY n.nspname, r.relname"

-- | The database-wide half: its name, its size on disk and the server's
-- version. A byte-for-byte copy of core's literal of the same name, under
-- the same rule as 'pgTableUsageSql'.
pgDatabaseInfoSql :: Text
pgDatabaseInfoSql =
  "SELECT current_database()::text, \
  \       pg_database_size(current_database())::bigint, \
  \       current_setting('server_version')"

-- | Run both statements, in one transaction on the notifier's only pool
-- (so under its 30s @statement_timeout@). 'Nothing' for the database half
-- only if Postgres returned no row, which it cannot; the handler reports
-- that as an error rather than inventing a size.
getPgTableUsage :: MonadIO m => SqlPersistT m (Maybe PgDatabaseInfo, [PgTableUsageLine])
getPgTableUsage = do
  infoRows <- rawSql pgDatabaseInfoSql []
  tableRows <- rawSql pgTableUsageSql []
  let info = case infoRows of
        [(Single name, Single bytes, Single version)] ->
          Just (PgDatabaseInfo name bytes version)
        _ -> Nothing
  pure
    ( info
    , [ PgTableUsageLine
          { ptuSchema         = schema
          , ptuTable          = table
          , ptuPartitioned    = partitioned
          , ptuPartitionCount = partitions
          , ptuLiveRows       = liveRows
          , ptuDeadRows       = deadRows
          , ptuEstimatedRows  = estimatedRows
          , ptuTableBytes     = tableBytes
          , ptuIndexBytes     = indexBytes
          , ptuTotalBytes     = tableBytes + indexBytes
          , ptuLastVacuum     = lastVacuum
          , ptuLastAnalyze    = lastAnalyze
          }
      | ( Single schema, Single table, Single partitioned, Single partitions
        , Single liveRows, Single deadRows, Single estimatedRows
        , Single tableBytes, Single indexBytes
        , Single lastVacuum, Single lastAnalyze ) <- tableRows
      ]
    )

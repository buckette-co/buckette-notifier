module Notifier.Types
  ( ChannelId (..)
  , ChannelToken (..)
  , ChannelKind (..)
  , channelKindToText
  , channelKindFromText
  , CreateChannelRequest (..)
  , CreateChannelResponse (..)
  , PollResponse (..)
  , ChannelDiagResp (..)
  , PgTableUsageLine (..)
  , PgDatabaseInfo (..)
  , PgTableUsageDetails (..)
  , pgTableUsageDetails
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), withText)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)

-- | Unguessable per-channel identifier, embedded in the delivery path
-- (@\/ch\/:channelId@). The only thing authorizing a delivery to a
-- channel without a signing secret; a channel with one also checks the
-- body's signature.
--
-- Wraps a 'UUID' rather than 'Text' so that an id which is not one cannot
-- be built at all: every way in -- a path segment ('FromHttpApiData'), a
-- JSON string ('FromJSON') -- parses, and 'Notifier.DB.Queries' never has
-- to trust that the text it is handed converts to the @uuid@ column's
-- type. It used to: a 'Text' newtype let @GET \/ch\/anything\/poll@
-- through to a partial conversion there, which answered an unauthenticated
-- request with a 500.
--
-- The wire format is unchanged -- the lowercase hyphenated form, in both
-- the path and JSON, which is what 'Data.UUID.toText' produced when the id
-- was minted as text.
newtype ChannelId = ChannelId UUID
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData)

-- | Bearer token required to long-poll a channel (@Authorization: Bearer
-- <token>@ on @GET \/ch\/:channelId\/poll@). Never appears in the delivery
-- path.
newtype ChannelToken = ChannelToken Text
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (FromJSON, ToJSON)

-- | Governs delivery-time behavior a channel's incoming @POST \/ch\/:id@
-- gets, before anything reaches the poll queue. Only two kinds ship:
-- 'KindNone' (today's behavior, queue verbatim) and 'KindBudgetz' (echo a
-- Mode B verification challenge instead of queueing it). Wire
-- representation is the lowercase kind name as a bare JSON string
-- (@"none"@\/@"buckette"@), not derived, so future kinds stay
-- self-documenting on the wire.
--
-- The second kind was spelled @"budgetz"@ until 2026-10-05. That spelling is
-- still read, in a request body and in a stored row, with no end date:
-- channels created before the rename keep it in their row (no migration
-- rewrites them) and older clients keep sending it. Only @"buckette"@ is
-- written. 'channelKindToText' and 'channelKindFromText' are the one place
-- both spellings live; the constructor keeps its name (code is not renamed).
data ChannelKind = KindNone | KindBudgetz
  deriving stock (Show, Eq, Generic)

-- | The spelling written to a response and to a channel's row.
channelKindToText :: ChannelKind -> Text
channelKindToText KindNone    = "none"
channelKindToText KindBudgetz = "buckette"

-- | Both spellings of the second kind; 'Nothing' for anything else.
channelKindFromText :: Text -> Maybe ChannelKind
channelKindFromText "none"     = Just KindNone
channelKindFromText "buckette" = Just KindBudgetz
channelKindFromText "budgetz"  = Just KindBudgetz
channelKindFromText _          = Nothing

instance ToJSON ChannelKind where
  toJSON = String . channelKindToText

instance FromJSON ChannelKind where
  parseJSON = withText "ChannelKind" $ \t -> case channelKindFromText t of
    Just kind -> pure kind
    Nothing   -> fail ("unknown channel kind: " <> T.unpack t <> " (expected \"none\" or \"buckette\")")

-- | Body of @POST \/channels@. 'ccrqMetadata' is opaque -- the notifier
-- never inspects it, only stores it and echoes it back on every
-- 'PollResponse' for that channel, the same "caller-opaque JSON blob
-- carried through and returned" shape budgetz-core's webhook\/callback
-- metadata already uses. 'ccrqKind' defaults to 'KindNone' when the key is
-- missing, so @{}@ is a valid body and existing callers are unaffected.
--
-- 'ccrqSecret' is the channel's signing secret:
-- when given, every delivery to the channel must carry a valid
-- @X-Buckette-Signature@ (see 'Notifier.API.Handlers.deliverHandler').
-- Missing or @null@ means no secret, today's behavior. It is write-only:
-- stored encrypted, never returned by any route; 'ccrSigned' and
-- 'cdrSigned' only say whether a channel has one.
data CreateChannelRequest = CreateChannelRequest
  { ccrqMetadata :: Maybe Value
  , ccrqKind     :: Maybe ChannelKind
  , ccrqSecret   :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CreateChannelResponse = CreateChannelResponse
  { ccrChannelId :: ChannelId
  , ccrToken     :: ChannelToken
  , ccrKind      :: ChannelKind
  , ccrSigned    :: Bool
    -- ^ Whether the channel was created with a signing secret.
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | 'prEvent' is 'Nothing' when the long-poll's wait budget was exhausted
-- with nothing queued -- not an error, mirrors budgetz-core's
-- @ConsumeShortfall@-on-timeout shape rather than a 404\/204. 'prMetadata'
-- is whatever was passed to 'CreateChannelRequest' at channel creation,
-- echoed on every poll so a holder that only kept the token\/channel id
-- still has its context.
data PollResponse = PollResponse
  { prEvent    :: Maybe Value
  , prMetadata :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Backlog (ep): one row of @GET \/admin\/channels@'s staleness
-- diagnostic, mirroring 'Notifier.DB.Queries.ChannelDiag' field-for-field
-- for the wire.
data ChannelDiagResp = ChannelDiagResp
  { cdrChannelId       :: ChannelId
  , cdrKind            :: ChannelKind
  , cdrCreatedAt       :: UTCTime
  , cdrLastNotifiedAt  :: Maybe UTCTime
  , cdrLastFetchedAt   :: Maybe UTCTime
  , cdrSigned          :: Bool
    -- ^ Whether deliveries to the channel must be signed.
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- ─── Diagnostics: pg-table-usage ─────────────────────────────────────────────
--
-- The notifier's own database, as Postgres accounts for it: the payload of
-- @GET \/admin\/diagnostics\/pg-table-usage@. Everything in this section is a
-- copy of budgetz-core's types of the same names
-- (@PgTableUsageLine@ and friends), field for field and JSON
-- name for JSON name, so that control-plane, which proxies this route, reads
-- a notifier's document with the record it already has for its own database
-- and for a core instance's.
--
-- A copy rather than an import because the services share no library, and a
-- shared package would mean editing every @.cabal@ file, which re-solves
-- every image's dependency layer. The SQL behind it is copied verbatim too
-- ('Notifier.DB.Queries.pgTableUsageSql'), and
-- @scripts\/check-pg-table-usage-sql.py@ fails when the copies differ.
-- Nothing compares these records: a renamed field here shows up as a 502
-- from control-plane's proxy, which decodes them strictly.

-- | One table. Every figure is one Postgres already keeps; nothing is
-- counted. A partitioned table is one line, its partitions summed under the
-- parent and only counted ('ptuPartitionCount').
data PgTableUsageLine = PgTableUsageLine
  { ptuSchema         :: Text
  , ptuTable          :: Text
  , ptuPartitioned    :: Bool
  , ptuPartitionCount :: Int
  , ptuLiveRows       :: Int
    -- ^ @n_live_tup@: the statistics system's running estimate.
  , ptuDeadRows       :: Int
    -- ^ @n_dead_tup@: rows vacuum has not reclaimed yet.
  , ptuEstimatedRows  :: Maybe Int
    -- ^ @pg_class.reltuples@. 'Nothing' when the table has never been
    -- analyzed: Postgres records that as @-1@, which is not a count.
  , ptuTableBytes     :: Int
  , ptuIndexBytes     :: Int
  , ptuTotalBytes     :: Int
    -- ^ 'ptuTableBytes' + 'ptuIndexBytes'.
  , ptuLastVacuum     :: Maybe UTCTime
  , ptuLastAnalyze    :: Maybe UTCTime
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | The database-wide half of the same report. Never serialized on its own:
-- it is folded into 'PgTableUsageDetails'.
data PgDatabaseInfo = PgDatabaseInfo
  { pdiDatabase      :: Text
  , pdiDatabaseBytes :: Int
    -- ^ @pg_database_size@. Larger than the sum of the tables: it also
    -- counts the system catalogs.
  , pdiServerVersion :: Text
  }
  deriving stock (Show, Eq, Generic)

-- | The whole document the route answers with. 'ptudTables' is every table,
-- largest first, and is never truncated: its length is set by the schema,
-- not by traffic.
data PgTableUsageDetails = PgTableUsageDetails
  { ptudDatabase        :: Text
  , ptudServerVersion   :: Text
  , ptudDatabaseBytes   :: Int
  , ptudTableCount      :: Int
  , ptudLiveRowsTotal   :: Int
  , ptudDeadRowsTotal   :: Int
  , ptudTableBytesTotal :: Int
  , ptudIndexBytesTotal :: Int
  , ptudTotalBytesTotal :: Int
  , ptudTables          :: [PgTableUsageLine]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Totals and ordering, as core computes them: largest first, ties broken
-- on the name so two calls against an idle database return the same order.
pgTableUsageDetails :: PgDatabaseInfo -> [PgTableUsageLine] -> PgTableUsageDetails
pgTableUsageDetails info tables = PgTableUsageDetails
  { ptudDatabase        = pdiDatabase info
  , ptudServerVersion   = pdiServerVersion info
  , ptudDatabaseBytes   = pdiDatabaseBytes info
  , ptudTableCount      = length tables
  , ptudLiveRowsTotal   = sum (map ptuLiveRows tables)
  , ptudDeadRowsTotal   = sum (map ptuDeadRows tables)
  , ptudTableBytesTotal = sum (map ptuTableBytes tables)
  , ptudIndexBytesTotal = sum (map ptuIndexBytes tables)
  , ptudTotalBytesTotal = sum (map ptuTotalBytes tables)
  , ptudTables          =
      sortOn (\t -> (negate (ptuTotalBytes t), ptuSchema t, ptuTable t)) tables
  }

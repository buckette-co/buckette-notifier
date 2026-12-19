module Notifier.DB.Pool
  ( makePool
  , StatementTimeout (..)
  , requestStatementTimeout
  , transactionPrelude
  , beginStatement
  , withTransactionPrelude
  ) where

import Control.Monad (void)
import Control.Monad.Logger (runNoLoggingT)
import Data.ByteString (ByteString)
import Data.IORef (newIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Database.Persist.Postgresql
  ( ConnectionPool
  , createBackend
  , createPostgresqlPoolTailored
  , getServerVersion
  )
import Database.Persist.Sql (LogFunc)
import Database.Persist.SqlBackend.Internal (SqlBackend (..))
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Types qualified as PG

-- | The @statement_timeout@ every transaction on a pool runs under. Mirror
-- of buckette-core's and control-plane's own (copied, not imported: the
-- notifier depends on neither service), kept in the same shape on purpose,
-- including applying it per transaction (@SET LOCAL@) rather than per
-- connection.
data StatementTimeout
  = StatementTimeoutMillis Int
    -- ^ @SET LOCAL statement_timeout = n@ at the start of every
    -- transaction. @n <= 0@ is the same as 'NoStatementTimeout'.
  | NoStatementTimeout
    -- ^ @SET LOCAL statement_timeout = 0@ (unlimited), said explicitly.
    -- Unused today; there for the day a second pool needs it.
  deriving (Eq, Show)

-- | The notifier's one pool's bound, the same as budgetz-core's request
-- pool: a single unbounded-cost query can't hold a pooled connection
-- indefinitely.
requestStatementTimeout :: StatementTimeout
requestStatementTimeout = StatementTimeoutMillis 30_000

-- | One pool: notifier has no scheduler or analytics workload to split out
-- yet (contrast budgetz-core's three pools) -- if that changes, follow the same substitution-not-a-second-
-- mechanism shape 'onAnalyticsPool'/'onSchedulerPool' establish there,
-- rather than growing a bespoke one here, and give the new pool its own
-- 'StatementTimeout'.
--
-- Every transaction opens with 'transactionPrelude', in the same message
-- as its @BEGIN@. Nothing is set per connection: behind a pooler in
-- transaction mode a session @SET@ stays on the server connection for the
-- next client, which is how budgetz-core's request pool's bound reached
-- its scheduler's DDL. The notifier's
-- database has no pooler in front of it today; this keeps that from
-- mattering the day it gets one, or a second pool.
--
-- persistent's own per-statement logging is silenced ('runNoLoggingT')
-- rather than wired to a tracer -- notifier doesn't carry buckette-core's
-- tracing apparatus, and stdout noise is exactly what that machinery
-- exists to avoid.
makePool :: Text -> Int -> StatementTimeout -> IO ConnectionPool
makePool connStr poolSize timeoutSetting =
  runNoLoggingT $
    createPostgresqlPoolTailored open getServerVersion (const (pure ())) (encodeUtf8 connStr) poolSize
  where
    -- persistent's own @open'@, which it does not export, step for step,
    -- with the backend's @BEGIN@ replaced. The constructor argument is
    -- @id@ for a plain 'SqlBackend' pool, so it is not needed.
    open
      :: (PG.Connection -> IO ())
      -> (PG.Connection -> IO (NonEmpty Word))
      -> ((PG.Connection -> SqlBackend) -> PG.Connection -> SqlBackend)
      -> ByteString
      -> LogFunc
      -> IO SqlBackend
    open modConn getVersion _construct cstr backendLog = do
      conn <- PG.connectPostgreSQL cstr
      modConn conn
      version <- getVersion conn
      statements <- newIORef mempty
      pure $
        withTransactionPrelude timeoutSetting conn $
          createBackend backendLog version statements conn

-- | Make every transaction this backend opens start with
-- 'transactionPrelude', sent with its @BEGIN@ as one simple query
-- ('beginStatement'), so no round trip is added. A caller asking for an
-- isolation level gets persistent's own @BEGIN@ and then the prelude.
withTransactionPrelude :: StatementTimeout -> PG.Connection -> SqlBackend -> SqlBackend
withTransactionPrelude timeoutSetting conn backend =
  backend {connBegin = begin}
  where
    begin getter mIsolation = case mIsolation of
      Nothing -> run (beginStatement timeoutSetting)
      Just _ -> do
        connBegin backend getter mIsolation
        mapM_ run (transactionPrelude timeoutSetting)
    -- Not a parameterized query: neither BEGIN nor SET takes bind
    -- parameters, and the value is an Int from our own configuration.
    run = void . PG.execute_ conn . PG.Query . encodeUtf8

-- | The first message of every transaction on a pool.
beginStatement :: StatementTimeout -> Text
beginStatement timeoutSetting = T.intercalate "; " ("BEGIN" : transactionPrelude timeoutSetting)

-- | What every transaction runs right after @BEGIN@. Only statements that
-- last as long as the transaction (@SET LOCAL@), never a session @SET@.
transactionPrelude :: StatementTimeout -> [Text]
transactionPrelude t = ["SET LOCAL statement_timeout = " <> T.pack (show (millis t))]
  where
    millis (StatementTimeoutMillis ms) | ms > 0 = ms
    millis _ = 0

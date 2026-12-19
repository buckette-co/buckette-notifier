-- | What a notifier pool's transaction carries: its own statement timeout, for the
-- transaction only, and nothing for the session.
--
-- The second half needs a database and runs only when
-- @NOTIFIER_TEST_DATABASE_URL@ is set (a scratch database; it touches no
-- table, only settings of its own sessions). It wraps one connection the
-- way pgbouncer in transaction mode hands one server connection to several
-- clients, and leaves a session value on it in between, the way another
-- client would. Twin of buckette-core's pool spec.
module Notifier.DB.PoolSpec (spec) where

import Control.Exception (bracket, try)
import Control.Monad (void)
import Data.ByteString.Char8 qualified as BS8
import Control.Monad.Trans.Reader (runReaderT)
import Data.Pool (destroyAllResources, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.Postgresql (openSimpleConn)
import Database.Persist.Sql (ConnectionPool, Single (..), SqlBackend, SqlPersistT, rawSql, runSqlConn, runSqlPool, toPersistValue)
import Database.PostgreSQL.Simple qualified as PG
import Notifier.DB.Pool
  ( StatementTimeout (..)
  , beginStatement
  , makePool
  , requestStatementTimeout
  , transactionPrelude
  , withTransactionPrelude
  )
import System.Environment (lookupEnv)
import Test.Hspec

spec :: Spec
spec = do
  describe "Notifier.DB.Pool.transactionPrelude" $ do
    it "the pool bounds its statements at 30s, for the transaction only" $
      transactionPrelude requestStatementTimeout
        `shouldBe` ["SET LOCAL statement_timeout = 30000"]

    it "unlimited is said explicitly, not left to the session" $ do
      transactionPrelude NoStatementTimeout `shouldBe` ["SET LOCAL statement_timeout = 0"]
      transactionPrelude (StatementTimeoutMillis 0) `shouldBe` ["SET LOCAL statement_timeout = 0"]
      transactionPrelude (StatementTimeoutMillis (-5)) `shouldBe` ["SET LOCAL statement_timeout = 0"]

    it "never sets anything for the session" $
      mapM_
        (`shouldSatisfy` T.isPrefixOf "SET LOCAL ")
        (concatMap transactionPrelude [NoStatementTimeout, StatementTimeoutMillis 0, requestStatementTimeout])

    it "the prelude rides in the BEGIN's own message" $
      beginStatement requestStatementTimeout
        `shouldBe` "BEGIN; SET LOCAL statement_timeout = 30000"

  describe "against a database (NOTIFIER_TEST_DATABASE_URL)" $ do
    it "each transaction runs under its own limit, whatever the shared connection was left with" $
      withDatabase $ \url -> bracket (PG.connectPostgreSQL (BS8.pack url)) PG.close $ \conn -> do
        base <- openSimpleConn (\_ _ _ _ -> pure ()) conn
        let bounded = withTransactionPrelude (StatementTimeoutMillis 100) conn base
            unlimited = withTransactionPrelude NoStatementTimeout conn base

        -- Another client left a tight bound on the connection: the
        -- unlimited pool is not bound by it, and leaves it as it was.
        leaveOnSession conn "100ms"
        inTransaction unlimited showTimeout `shouldReturn` "0"
        inTransaction unlimited (sleep 0.3) `shouldReturn` ()
        sessionTimeout conn `shouldReturn` "100ms"

        -- Another client left "unlimited": the bounded pool is bounded anyway.
        leaveOnSession conn "0"
        inTransaction bounded showTimeout `shouldReturn` "100ms"
        timedOut <- try @PG.SqlError (inTransaction bounded (sleep 0.3))
        either (Just . PG.sqlState) (const Nothing) timedOut `shouldBe` Just "57014"
        sessionTimeout conn `shouldReturn` "0"

    it "a real pool carries the bound in its transactions and not on its connection" $
      withDatabase $ \url ->
        bracket (makePool (T.pack url) 1 (StatementTimeoutMillis 100)) destroyAllResources $ \pool -> do
          onPool pool showTimeout `shouldReturn` "100ms"
          timedOut <- try @PG.SqlError (onPool pool (sleep 0.3))
          either (Just . PG.sqlState) (const Nothing) timedOut `shouldBe` Just "57014"
          -- The same connection outside any transaction (the pool holds
          -- one): the bound ended with the transaction, nothing is left on
          -- the session for the next client of a shared server connection.
          withResource pool (runReaderT showTimeout) `shouldNotReturn` "100ms"

withDatabase :: (String -> IO ()) -> IO ()
withDatabase body =
  lookupEnv "NOTIFIER_TEST_DATABASE_URL"
    >>= maybe (pendingWith "NOTIFIER_TEST_DATABASE_URL is not set") body

inTransaction :: SqlBackend -> SqlPersistT IO a -> IO a
inTransaction backend action = runSqlConn action backend

onPool :: ConnectionPool -> SqlPersistT IO a -> IO a
onPool pool action = runSqlPool action pool

-- | A session-level value, set outside any transaction: what another
-- client of a pgbouncer server connection can leave behind.
leaveOnSession :: PG.Connection -> String -> IO ()
leaveOnSession conn value =
  void (PG.query conn "SELECT set_config('statement_timeout', ?, false)" (PG.Only value) :: IO [PG.Only Text])

sessionTimeout :: PG.Connection -> IO Text
sessionTimeout conn = do
  rows <- PG.query_ conn "SHOW statement_timeout"
  case rows of
    [PG.Only v] -> pure v
    _ -> fail "SHOW statement_timeout returned no row"

showTimeout :: SqlPersistT IO Text
showTimeout = single "SHOW statement_timeout"

single :: Text -> SqlPersistT IO Text
single sql = do
  rows <- rawSql sql []
  case rows of
    [Single v] -> pure v
    _ -> error ("no single row from " <> T.unpack sql)

sleep :: Double -> SqlPersistT IO ()
sleep seconds = do
  _ <- rawSql "SELECT pg_sleep(?)::text" [toPersistValue seconds] :: SqlPersistT IO [Single Text]
  pure ()

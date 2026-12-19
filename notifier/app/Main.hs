module Main (main) where

import Control.Concurrent.Async (race)
import Control.Exception (displayException)
import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (Proxy))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Network.HTTP.Types (hAuthorization, hContentType)
import Network.Wai (Application)
import Network.Wai.Handler.Warp (run)
import Network.Wai.Middleware.Cors
  ( CorsResourcePolicy (..)
  , cors
  , simpleCorsResourcePolicy
  )
import Notifier.API.Definition (NotifierAPI)
import Notifier.API.Handlers (server)
import Notifier.App (newEnv)
import Notifier.Crypto qualified as Crypto
import Notifier.DB.Pool (makePool, requestStatementTimeout)
import Notifier.Forward.Send (newForwardManager)
import Notifier.Forward.Target (OriginOverrides (..))
import Notifier.Forward.Worker (runForwardWorker, trySync)
import Notifier.Migrate qualified as Migrate
import Notifier.Wayfinding (unknownRouteMiddleware)
import CryptoKat (renderFailure)
import CryptoKat.SelfTest qualified as SelfTest
import Servant (serve)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (ExitFailure), exitFailure, exitWith)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import Text.Read (readMaybe)

-- | Same @[]@\/@["migrate"]@ dispatch shape as budgetz-core's and
-- control-plane's own @Main.hs@.
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  case args of
    []          -> runServer
    ["migrate"] -> migrateCommand
    ["gen-secret", "master-key"] -> TIO.putStrLn =<< Crypto.generateMasterKeyText
    ["selftest"] -> SelfTest.selfTestMain
    _           -> do
      hPutStrLn stderr ("unrecognized arguments: " <> unwords args)
      hPutStrLn stderr "usage: notifier [migrate | gen-secret master-key | selftest]"
      exitFailure

-- | Applies every not-yet-applied file under @migrations/@ and exits.
-- Idempotent -- safe to run on every deploy. See 'Notifier.Migrate'.
migrateCommand :: IO ()
migrateCommand = do
  dbUrl <- requireEnv "DATABASE_URL"
  Migrate.runMigrations (T.unpack dbUrl)

runServer :: IO ()
runServer = do
  requireCryptoSelfTest
  dbUrl <- requireEnv "DATABASE_URL"
  port <- fromMaybe 8095 . (readMaybe =<<) <$> lookupEnv "NOTIFIER_PORT"
  adminSecret <- lookupEnv "NOTIFIER_ADMIN_SECRET"
  -- The secret being retired during a rotation,
  -- accepted beside the current one until the variable is removed.
  adminSecretPrevious <- nonEmpty <$> lookupEnv "NOTIFIER_ADMIN_SECRET_PREVIOUS"
  poolSize <- fromMaybe 10 . (readMaybe =<<) <$> lookupEnv "NOTIFIER_DB_POOL_SIZE"
  masterKey <- readMasterKey
  requireMigrationsUpToDate dbUrl
  slackOrigin <- nonEmpty <$> lookupEnv "NOTIFIER_FORWARD_SLACK_ORIGIN"
  discordOrigin <- nonEmpty <$> lookupEnv "NOTIFIER_FORWARD_DISCORD_ORIGIN"
  pagerDutyOrigin <- nonEmpty <$> lookupEnv "NOTIFIER_FORWARD_PAGERDUTY_ORIGIN"
  pool <- makePool dbUrl poolSize requestStatementTimeout
  manager <- newForwardManager
  let origins = OriginOverrides
        { ooSlack = T.pack <$> slackOrigin
        , ooDiscord = T.pack <$> discordOrigin
        , ooPagerDuty = T.pack <$> pagerDutyOrigin
        }
      env = newEnv pool adminSecret adminSecretPrevious masterKey manager origins
      app = applyCors (unknownRouteMiddleware (serve (Proxy :: Proxy NotifierAPI) (server env)))
  putStrLn ("notifier: listening on :" <> show port <> statusOf adminSecret <> " (CORS: any origin, no credentials)")
  putStrLn (signingStatus masterKey)
  case (adminSecret, adminSecretPrevious) of
    (Just _, Just _) -> putStrLn "notifier: NOTIFIER_ADMIN_SECRET_PREVIOUS is set: the previous admin secret is accepted beside the current one; remove it once control-plane holds the new one"
    (Nothing, Just _) -> putStrLn "notifier: NOTIFIER_ADMIN_SECRET_PREVIOUS is ignored: NOTIFIER_ADMIN_SECRET is unset"
    _ -> pure ()
  let announce var name real = mapM_ (\o -> putStrLn ("notifier: " <> var <> " is set: " <> name <> " messages go to " <> o <> " instead of " <> real <> " (for tests only)"))
  announce "NOTIFIER_FORWARD_SLACK_ORIGIN" "Slack" "https://hooks.slack.com" slackOrigin
  announce "NOTIFIER_FORWARD_DISCORD_ORIGIN" "Discord" "https://discord.com" discordOrigin
  announce "NOTIFIER_FORWARD_PAGERDUTY_ORIGIN" "PagerDuty" "https://events.pagerduty.com" pagerDutyOrigin
  -- The forward worker runs beside the server. 'race' cancels it when the
  -- server ends; the worker ending first (it loops forever and survives
  -- what an iteration throws, so that is a bug or a fatal error) stops the
  -- process with status 70 for the supervisor to restart, rather than
  -- leaving a notifier that queues messages nobody sends.
  ended <- race (trySync (runForwardWorker env)) (run port app)
  case ended of
    Right () -> pure ()
    Left r -> do
      hPutStrLn stderr ("notifier: the forward worker ended" <> either ((": " <>) . displayException) (const "") r <> "; exiting")
      exitWith (ExitFailure 70)
  where
    nonEmpty (Just v) | not (null v) = Just v
    nonEmpty _ = Nothing
    signingStatus Nothing  = "notifier: NOTIFIER_SECRETS_MASTER_KEY unset -- channels with a signing secret cannot be created, and deliveries to channels that have one are refused (503)"
    signingStatus (Just _) = "notifier: signed channels enabled (NOTIFIER_SECRETS_MASTER_KEY set)"
    statusOf Nothing  = " (NOTIFIER_ADMIN_SECRET unset -- channel creation is unauthenticated)"
    statusOf (Just _) = " (channel creation gated on NOTIFIER_ADMIN_SECRET)"

-- | CORS for the whole notifier: __any origin, and never credentials__.
--
-- == DO NOT ADD COOKIE-BASED (OR ANY AMBIENT) AUTHENTICATION TO THE NOTIFIER
--
-- This policy answers @Access-Control-Allow-Origin: *@ to every browser, on
-- every route. That is safe for exactly one reason: __nothing here is
-- authorized by something a browser attaches on its own.__ A channel is
-- authorized by its bearer token (@Authorization@ header) or by the
-- @?token=@ query parameter on the SSE route; a delivery by the unguessable
-- channel id in its URL; channel creation, listing and deletion by the
-- @X-Notifier-Admin-Secret@ header. Each of those has to be put on the
-- request by code that already holds the secret, so letting any origin's
-- JavaScript read the response gives away nothing it could not already get
-- with @curl@.
--
-- A cookie, HTTP basic auth, a client certificate or an IP allow-list would
-- break that: the browser sends those by itself, to any page that asks. With
-- this policy in place, any website a signed-in person visits could then
-- read their channels. So:
--
--   * __Never__ authorize a notifier route by a cookie or any other
--     credential the browser adds without being told to.
--   * __Never__ set @corsOrigins@ to @Just (_, True)@ here, i.e. never
--     send @Access-Control-Allow-Credentials: true@. Browsers refuse it
--     together with @*@, and "fixing" that by echoing the request's origin
--     is how the hole above gets opened.
--   * If a route ever does need ambient credentials, it needs an origin
--     allow-list and a different policy, on that route, decided on purpose:
--     this function is then the thing to replace, not to extend.
--
-- Why any origin at all, rather than the allow-list this replaced
-- (@NOTIFIER_CORS_ALLOWED_ORIGINS@, removed 2026-10-04): the notifier exists
-- mostly so that a CLI behind a NAT can receive callbacks, and the Console's
-- live feed is a second user of the same tokens. An allow-list protected
-- nothing a token did not already protect, while a fleet member missing the
-- right origin failed for browsers only, as a blocked request the page could
-- not tell from the notifier being down.
-- The variable is no longer read: a deployment that still sets it is
-- unaffected, and gains nothing by it.
--
-- @Authorization@ is allowed as a request header even though the browser
-- path uses the query parameter instead -- it costs nothing, and without it
-- a @fetch@-driven client would hit a preflight failure rather than an auth
-- failure, which is a much harder thing to read.
applyCors :: Application -> Application
applyCors = cors (const (Just corsPolicy))
  where
    corsPolicy =
      simpleCorsResourcePolicy
        { -- 'Nothing' is "any origin", answered as a literal @*@ and with
          -- no @Access-Control-Allow-Credentials@. See the warning above
          -- before changing this line.
          corsOrigins = Nothing
        , corsRequestHeaders = [hContentType, hAuthorization]
        }

-- | First thing at boot, before configuration is read or the port opened:
-- the known-answer checks of
-- "CryptoKat.SelfTest" on this machine. A wrong answer stops the boot with
-- status 'SelfTest.failedExitCode' (71). The notifier has no event
-- vocabulary of its own, so these are plain lines like its other boot
-- lines. @notifier selftest@ runs the same checks without starting
-- anything.
requireCryptoSelfTest :: IO ()
requireCryptoSelfTest = do
  report <- SelfTest.runSelfTest
  if SelfTest.passed report
    then putStrLn ("notifier: crypto self-test passed vectors=" <> show (SelfTest.vectorCount report) <> " elapsed_ms=" <> T.unpack (SelfTest.elapsedMillisText report))
    else do
      let fs = SelfTest.reportFailures report
      hPutStrLn stderr ("notifier: crypto self-test failed, refusing to start failed=" <> show (length fs))
      mapM_ (TIO.hPutStrLn stderr . ("notifier:   " <>) . renderFailure) (take 5 fs)
      exitWith (ExitFailure SelfTest.failedExitCode)

-- | Refuses to boot against a schema older than what this binary expects --
-- same posture budgetz-core's own 'requireMigrationsUpToDate' takes, rather
-- than ever migrating as a side effect of boot.
requireMigrationsUpToDate :: Text -> IO ()
requireMigrationsUpToDate dbUrl = do
  pending <- Migrate.pendingMigrations (T.unpack dbUrl)
  if null pending
    then pure ()
    else do
      hPutStrLn stderr $
        "pending migrations: " <> unwords (map fst pending) <> "; run `notifier migrate` first"
      exitFailure

-- | @NOTIFIER_SECRETS_MASTER_KEY@: optional, but a value that is set and
-- does not decode to 32 bytes stops the boot rather than being ignored.
-- Unset or empty means signed channels are unavailable.
readMasterKey :: IO (Maybe ByteString)
readMasterKey = do
  mRaw <- lookupEnv "NOTIFIER_SECRETS_MASTER_KEY"
  case mRaw of
    Nothing -> pure Nothing
    Just "" -> pure Nothing
    Just raw -> case Crypto.parseMasterKey (T.pack raw) of
      Right key -> pure (Just key)
      Left err  -> hPutStrLn stderr err >> exitFailure

requireEnv :: String -> IO Text
requireEnv key =
  maybe (ioError . userError $ "missing required env var: " <> key) (pure . T.pack)
    =<< lookupEnv key

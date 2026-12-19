{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The forwarders' egress: one background thread per notifier process,
-- every 'tickMicros', claims due outbox rows and sends them.
--
-- What holds where:
--
--   * __No row is sent twice inside its lease.__ The claim writes the lease
--     in the selecting statement ('Queries.claimDueRows'), and only for
--     forwarders with no row leased, so one forwarder is served by one
--     process at a time. A process killed mid-send may send a row once more
--     after the lease expires; acceptable for a notification.
--   * __Order per forwarder.__ Its rows go oldest first, one at a time, a
--     second apart. At the first failure worth retrying the forwarder's
--     remaining rows are given back, due no earlier than the failed one, so
--     a later message never overtakes an earlier one.
--   * __Retries.__ No answer, a 5xx or a 429 is retried: 30s doubling to 30
--     min, or the target's @Retry-After@ when larger, 8 attempts in all,
--     then the row is dropped and the forwarder's @last_error@ says so. A
--     429 also pauses the whole forwarder until then, rows queued later
--     included.
--   * __Refusals.__ Any other answer (a 4xx, a redirect) is final for that
--     row and is counted against the forwarder; the third in a row disables
--     it, with the reason, and drops its queue.
--   * __Bursts.__ More than 'foldAbove' rows due at once for one forwarder:
--     the first 'sendFirst' are sent, the rest folded into one summary
--     (Slack, Discord). A target that is not folded (PagerDuty, whose dedup
--     key collapses repeats) is sent 'unfoldedPerIteration' rows at most,
--     and the rest are given back for the next iteration, so one
--     iteration stays inside the claim's lease.
--   * __Spacing.__ One forwarder's messages go
--     'Notifier.Forward.Target.spacingMicros' apart (1s Slack, 2s Discord,
--     0.5s PagerDuty).
--
-- The loop survives what an iteration throws ('trySync', synchronous
-- exceptions only, so the shutdown's cancel still ends it); @Main@ exits
-- the process if the thread ever ends.
module Notifier.Forward.Worker
  ( runForwardWorker
  , trySync
  , tickMicros
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (SomeAsyncException, SomeException, bracket_, displayException, fromException, throwIO, try)
import Control.Monad (forM_, forever, void, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Notifier.Forward.Throttle (forgetAfter)
import Notifier.App (Env (..), withDb)
import Notifier.Crypto qualified as Crypto
import Notifier.DB.Forwarders (Forwarder (..), OutboxRow (..))
import Notifier.DB.Forwarders qualified as Queries
import Notifier.DB.Queries (SealedSecret (..))
import Notifier.Forward.Buckette (renderSummary)
import Notifier.Forward.Send (Outcome (..), SendResult (..), sendMessage)
import Notifier.Forward.Target (Target, spacingMicros)
import Data.Aeson (Value)
import System.IO (hPutStrLn, stderr)

tickMicros :: Int
tickMicros = 2_000_000

-- | Rows claimed per iteration, across forwarders.
claimLimit :: Int
claimLimit = 200

-- | Forwarders sent to at once.
concurrentForwarders :: Int
concurrentForwarders = 10

maxAttempts :: Int
maxAttempts = 8

refusalsBeforeDisable :: Int
refusalsBeforeDisable = 3

foldAbove, sendFirst :: Int
foldAbove = 20
sendFirst = 5

-- | Rows sent per iteration to a forwarder whose bursts are not folded.
unfoldedPerIteration :: Int
unfoldedPerIteration = 20

runForwardWorker :: Env -> IO ()
runForwardWorker env = do
  lastPrune <- newIORef Nothing
  forever $ do
    r <- trySync (pruneThrottleStates env lastPrune >> iteration env)
    case r of
      Right () -> pure ()
      Left e -> hPutStrLn stderr ("notifier: forward worker iteration failed: " <> displayException e)
    threadDelay tickMicros

-- | Every 'pruneEverySeconds' at most, deletes the throttle's states not
-- touched for 'Notifier.Forward.Throttle.forgetAfter'.
pruneThrottleStates :: Env -> IORef (Maybe UTCTime) -> IO ()
pruneThrottleStates env ref = do
  now <- getCurrentTime
  previous <- readIORef ref
  when (maybe True (\t -> diffUTCTime now t >= pruneEverySeconds) previous) $ do
    writeIORef ref (Just now)
    void (withDb env (Queries.pruneThrottles (addUTCTime (negate forgetAfter) now)))

pruneEverySeconds :: NominalDiffTime
pruneEverySeconds = 600

-- | 'try' for synchronous exceptions only: an asynchronous one (the cancel
-- that stops the thread) is re-thrown, so it is never mistaken for a
-- failed iteration.
trySync :: IO a -> IO (Either SomeException a)
trySync act = try act >>= \case
  Left e | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
  other -> pure other

iteration :: Env -> IO ()
iteration env = do
  rows <- withDb env (Queries.claimDueRows claimLimit)
  when (not (null rows)) $ do
    forwarders <- withDb env (Queries.getForwardersByIds (nub (map orForwarderId rows)))
    let byForwarder = Map.fromListWith (flip (<>)) [(orForwarderId r, [r]) | r <- rows]
        groups =
          [ (f, sortOn (\r -> (orCreatedAt r, orId r)) rs)
          | f <- forwarders
          , Just rs <- [Map.lookup (fId f) byForwarder]
          ]
    sem <- newQSem concurrentForwarders
    forConcurrently_ groups $ \(f, rs) ->
      bracket_ (waitQSem sem) (signalQSem sem) $ do
        r <- trySync (serveForwarder env f rs)
        case r of
          Right () -> pure ()
          Left e -> do
            -- The rows stay leased and come back when the lease ends.
            hPutStrLn stderr ("notifier: forwarder " <> show (fId f) <> " failed: " <> displayException e)

-- | One message to send and the rows it stands for: one row, or the rows a
-- summary folds.
data Message = Message
  { mRows :: [OutboxRow]
  , mBody :: Value
    -- ^ The row's body, or the summary's.
  }

serveForwarder :: Env -> Forwarder -> [OutboxRow] -> IO ()
serveForwarder env f rows = do
  now <- getCurrentTime
  case openCredential env (fSealed f) of
    Left err -> withDb env $ do
      Queries.recordError (fId f) now err
      Queries.releaseRows (map orId rows) (addUTCTime 300 now)
    Right credential -> do
      let (messages, later) = messagesOf (fTarget f) rows
      withDb env (Queries.releaseRows (map orId later) now)
      go credential messages
  where
    go _ [] = pure ()
    go credential (m : rest) = do
      result <- sendMessage (envHttpManager env) (envOrigins env) (fTarget f) credential (mBody m)
      now <- getCurrentTime
      let ids = map orId (mRows m)
          restIds = concatMap (map orId . mRows) rest
      case srOutcome result of
        Delivered -> do
          withDb env (Queries.deleteOutboxRows ids >> Queries.recordSent (fId f) now)
          continue credential rest
        Refused -> do
          disabled <- withDb env $ do
            Queries.deleteOutboxRows ids
            n <- Queries.recordPermanentFailure (fId f) now (srDetail result)
            if n >= refusalsBeforeDisable
              then do
                Queries.disableAfterFailures (fId f)
                  ("disabled after " <> tshow n <> " refusals in a row; the last: " <> srDetail result)
                pure True
              else pure False
          if disabled then pure () else continue credential rest
        Retry retryAfter -> retryLater now restIds (mRows m) retryAfter (srDetail result) False
        RateLimited retryAfter -> retryLater now restIds (mRows m) retryAfter (srDetail result) True

    continue credential rest = do
      when (not (null rest)) (threadDelay (spacingMicros (fTarget f)))
      go credential rest

    retryLater now restIds failedRows retryAfter detail pause = do
      let attempt = maximum (map orAttempts failedRows) + 1
          at = addUTCTime (retryDelay attempt retryAfter) now
      withDb env $ do
        if attempt >= maxAttempts
          then do
            Queries.deleteOutboxRows (map orId failedRows)
            Queries.recordError (fId f) now ("dropped after " <> tshow attempt <> " attempts; the last: " <> detail)
          else do
            forM_ failedRows $ \r -> Queries.rescheduleRow (orId r) at
            Queries.recordError (fId f) now detail
        Queries.releaseRows restIds at
        when pause (Queries.pauseForwarder (fId f) at)

openCredential :: Env -> SealedSecret -> Either Text Text
openCredential env sealed = case envSecretsMasterKey env of
  Nothing -> Left "NOTIFIER_SECRETS_MASTER_KEY is not configured: forwarders cannot send"
  Just key -> case Crypto.decryptSecret key (ssNonce sealed) (ssCiphertext sealed) of
    Left _   -> Left "this forwarder's credential cannot be read (master key changed?)"
    Right bs -> Right (TE.decodeUtf8Lenient bs)

-- | The messages to send now, and the rows given back for later (only for a
-- target that is not folded).
messagesOf :: Target -> [OutboxRow] -> ([Message], [OutboxRow])
messagesOf target rows
  | length rows > foldAbove
  , let (first, folded) = splitAt sendFirst rows
  , Just summary <- renderSummary target (length folded) (countByEvent folded) =
      (map single first <> [Message { mRows = folded, mBody = summary }], [])
  | otherwise =
      let (now, later) = splitAt unfoldedPerIteration rows
      in (map single now, later)
  where
    single r = Message { mRows = [r], mBody = orBody r }

countByEvent :: [OutboxRow] -> [(Text, Int)]
countByEvent rows = Map.toList (Map.fromListWith (+) [(orEvent r, 1) | r <- rows])

-- | 30s doubling per attempt, capped at 30 min; the target's Retry-After
-- when larger.
retryDelay :: Int -> Maybe Int -> NominalDiffTime
retryDelay attempt retryAfter =
  fromIntegral (max backoff (maybe 0 (min 3600 . max 0) retryAfter))
  where
    backoff = min 1800 (30 * 2 ^ (max 0 (attempt - 1)) :: Int)

tshow :: Show a => a -> Text
tshow = T.pack . show

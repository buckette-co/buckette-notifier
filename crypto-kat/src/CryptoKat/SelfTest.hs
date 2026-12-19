-- | The crypto self-test the three services run at boot and from their
-- @selftest@ subcommand: 'CryptoKat.results'
-- forced and timed, and the words both callers print.
--
-- A service that boots runs 'runSelfTest' before it opens its port and,
-- on a failure, says so through its own log vocabulary and exits with
-- 'failedExitCode'. @<binary> selftest@ is 'selfTestMain': one line per
-- algorithm on stdout, then exit 0 or 'failedExitCode'. That subcommand is
-- what a release step runs on each target: a port that answers is not
-- proof that the crypto gives the right answers on that CPU (a
-- crypto library once booted cleanly on a server and then died with SIGILL
-- on its first real request, using instructions that CPU lacked).
module CryptoKat.SelfTest
  ( Report (..)
  , runSelfTest
  , passed
  , vectorCount
  , reportFailures
  , elapsedMillisText
  , reportLines
  , failedExitCode
  , selfTestMain
  ) where

import Control.Exception (evaluate)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTimeNSec)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hFlush, stdout)

import CryptoKat

data Report = Report
  { reportResults :: [Result]
  , reportNanos   :: Integer
  -- ^ How long the checks took, from the first vector to the last
  -- verdict.
  }
  deriving stock (Eq, Show)

-- | Run every check and time it. 'results' is a top-level value, so in a
-- process the work is done by the first call and a later call only reads
-- it back (and reports the time of that read): a service calls this once.
runSelfTest :: IO Report
runSelfTest = do
  start <- getMonotonicTimeNSec
  -- Counting every case and every failure forces each verdict: a vector's
  -- check runs to decide whether it is in the failure list.
  _ <- evaluate (sum [resCases r + length (resFailures r) | r <- results])
  end <- getMonotonicTimeNSec
  pure (Report results (fromIntegral (end - start)))

passed :: Report -> Bool
passed = all (null . resFailures) . reportResults

vectorCount :: Report -> Int
vectorCount = sum . map resCases . reportResults

reportFailures :: Report -> [Failure]
reportFailures = concatMap resFailures . reportResults

-- | The elapsed time in milliseconds with one decimal, e.g. @"312.4"@.
elapsedMillisText :: Report -> Text
elapsedMillisText r =
  let tenths = reportNanos r `div` 100000
   in T.pack (show (tenths `div` 10)) <> "." <> T.pack (show (tenths `mod` 10))

-- | One line per algorithm (@pass@ or @FAIL@, its name, the vectors run),
-- each failing algorithm followed by its first few failures indented, and
-- a closing summary line. What @selftest@ prints.
reportLines :: Report -> [Text]
reportLines r =
  concatMap algorithmLines (reportResults r) <> [summary]
  where
    algorithmLines res =
      let fs = resFailures res
          verdict = if null fs then "pass" else "FAIL"
          shown = take maxShown fs
          more = length fs - length shown
       in [ verdict <> " " <> algorithmName (resAlgorithm res)
              <> " vectors=" <> tshow (resCases res)
              <> (if null fs then "" else " failed=" <> tshow (length fs))
          ]
            <> map (("  " <>) . renderFailure) shown
            <> ["  ... and " <> tshow more <> " more" | more > 0]
    summary =
      (if passed r then "crypto self-test passed" else "crypto self-test FAILED")
        <> " vectors=" <> tshow (vectorCount r)
        <> " failed=" <> tshow (length (reportFailures r))
        <> " elapsed_ms=" <> elapsedMillisText r
    maxShown = 5
    tshow :: Show a => a -> Text
    tshow = T.pack . show

-- | The exit status of a process whose crypto self-test failed, at boot or
-- from @selftest@. Its own value so that @systemctl status@ says why a
-- unit did not start without the log: not 1 (a refused boot for another
-- reason, an uncaught exception), not 70 (the scheduler or the notifier's
-- forward worker ended), not 128+N (a signal, such as 132 for SIGILL).
failedExitCode :: Int
failedExitCode = 71

-- | The @selftest@ subcommand: print 'reportLines' on stdout and exit 0 on
-- a pass, 'failedExitCode' otherwise. Needs no configuration, no database
-- and no network, so it runs on any host the binary can be copied to.
selfTestMain :: IO ()
selfTestMain = do
  report <- runSelfTest
  mapM_ TIO.putStrLn (reportLines report)
  hFlush stdout
  if passed report
    then pure ()
    else exitWith (ExitFailure failedExitCode)

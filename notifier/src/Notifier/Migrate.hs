{-# LANGUAGE TemplateHaskell #-}

-- | Applies @migrations/*.sql@ against notifier's own Postgres database,
-- tracked by a @schema_migrations@ table so re-running is a no-op --
-- same shape as buckette-core's and control-plane's, duplicated
-- rather than shared since all three packages already have separate
-- builds, databases, and migration directories that are never
-- cross-applied. No pre-@schema_migrations@ backfill path
-- here, unlike budgetz-core's: notifier's schema was born with this
-- tracking table, there is no earlier untracked schema to reconcile.
module Notifier.Migrate
  ( embeddedMigrations
  , pendingMigrations
  , runMigrations
  ) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.FileEmbed (embedDir)
import Data.List (sortOn)
import System.Exit (ExitCode (..))
import System.Process (proc, readCreateProcessWithExitCode)

-- | Every @migrations/*.sql@ file at compile time, sorted by filename (the
-- leading zero-padded number is the ordering key).
--
-- Gotcha, same as budgetz-core's own copy of this comment: 'embedDir' only
-- retriggers GHC's TH rebuild when the content of __this module__ changes,
-- not when a file merely appears in @migrations/@ -- editing this doc
-- comment (or @cabal clean@) is what forces a new migration file to
-- actually get picked up. @touch@ing this file is *not* enough: cabal
-- compares content hashes, not mtimes. Applies to editing an existing
-- migration too, not just adding one.
-- (Last forced for 009_forward_throttle.sql, and for the comment-only
-- edits of 001-009 before the public export.)
embeddedMigrations :: [(FilePath, ByteString)]
embeddedMigrations = sortOn fst $(embedDir "migrations")

-- | Migrations not yet recorded as applied.
pendingMigrations :: String -> IO [(FilePath, ByteString)]
pendingMigrations dbUrl = do
  ensureTrackingTable dbUrl
  applied <- appliedMigrations dbUrl
  pure [(f, c) | (f, c) <- embeddedMigrations, f `notElem` applied]

-- | Applies every not-yet-applied migration, in order. Safe to run
-- repeatedly.
runMigrations :: String -> IO ()
runMigrations dbUrl = do
  pending <- pendingMigrations dbUrl
  if null pending
    then putStrLn "notifier: migrations up to date"
    else forM_ pending $ \(f, c) -> do
      psqlScript dbUrl (BS8.unpack c)
      recordApplied dbUrl f
      putStrLn ("notifier: applied migration " <> f)

-- ─── Internal: psql plumbing ───────────────────────────────────────────────

ensureTrackingTable :: String -> IO ()
ensureTrackingTable dbUrl =
  psqlCommand
    dbUrl
    "CREATE TABLE IF NOT EXISTS schema_migrations \
    \(filename TEXT PRIMARY KEY, applied_at TIMESTAMPTZ NOT NULL DEFAULT now());"

appliedMigrations :: String -> IO [FilePath]
appliedMigrations dbUrl =
  map BS8.unpack . filter (not . BS8.null) . BS8.lines . BS8.pack
    <$> psqlQuery dbUrl "SELECT filename FROM schema_migrations ORDER BY filename;"

-- | Filenames only ever come from 'embeddedMigrations' (compile-time
-- constants matching @^[0-9]+_[a-zA-Z0-9_]+\\.sql$@), never user input, so
-- splicing one into a literal is safe.
recordApplied :: String -> FilePath -> IO ()
recordApplied dbUrl filename =
  psqlCommand dbUrl $
    "INSERT INTO schema_migrations (filename) VALUES ('" <> filename <> "') ON CONFLICT DO NOTHING;"

psqlCommand :: String -> String -> IO ()
psqlCommand dbUrl sql = do
  (ec, _out, err) <-
    readCreateProcessWithExitCode (proc "psql" [dbUrl, "-v", "ON_ERROR_STOP=1", "-c", sql]) ""
  case ec of
    ExitSuccess -> pure ()
    ExitFailure n -> ioError (userError ("psql command failed (exit " <> show n <> "): " <> err))

psqlQuery :: String -> String -> IO String
psqlQuery dbUrl sql = do
  (ec, out, err) <-
    readCreateProcessWithExitCode (proc "psql" [dbUrl, "-v", "ON_ERROR_STOP=1", "-tA", "-c", sql]) ""
  case ec of
    ExitSuccess -> pure out
    ExitFailure n -> ioError (userError ("psql query failed (exit " <> show n <> "): " <> err))

-- | Applies one migration file's full (possibly multi-statement) SQL via
-- @psql -f -@, fed over stdin rather than a file path, since the content
-- came from the compiled-in embed, not a live @migrations/@ directory.
psqlScript :: String -> String -> IO ()
psqlScript dbUrl sql = do
  (ec, _out, err) <-
    readCreateProcessWithExitCode (proc "psql" [dbUrl, "-v", "ON_ERROR_STOP=1", "-f", "-"]) sql
  case ec of
    ExitSuccess -> pure ()
    ExitFailure n -> ioError (userError ("psql script failed (exit " <> show n <> "): " <> err))

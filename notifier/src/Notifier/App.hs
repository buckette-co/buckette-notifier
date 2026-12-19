module Notifier.App
  ( Env (..)
  , newEnv
  , withDb
  ) where

import Data.ByteString (ByteString)
import Database.Persist.Postgresql (ConnectionPool, runSqlPool)
import Database.Persist.Sql (SqlPersistT)
import Network.HTTP.Client (Manager)
import Notifier.Forward.Target (OriginOverrides)

data Env = Env
  { envDbPool      :: ConnectionPool
  , envAdminSecret :: Maybe String
  -- ^ Compared against the @X-Notifier-Admin-Secret@ header on channel
  -- creation. 'Nothing' (unset env var) disables the check -- fine for
  -- local exercising by hand, not for anything reachable by anyone else.
  -- The forwarder routes are the exception: they refuse every call when it
  -- is unset ('Notifier.API.Forwarders'). Checked only through
  -- "Notifier.AdminSecret".
  , envAdminSecretPrevious :: Maybe String
  -- ^ @NOTIFIER_ADMIN_SECRET_PREVIOUS@: the secret being retired during a
  -- rotation, accepted beside 'envAdminSecret' until it is removed.
  -- Ignored when 'envAdminSecret' is unset.
  , envSecretsMasterKey :: Maybe ByteString
  -- ^ @NOTIFIER_SECRETS_MASTER_KEY@, 32 bytes ('Notifier.Crypto'). Optional:
  -- unset, the notifier runs as before, refuses to create a channel with a
  -- signing secret (503), and refuses deliveries to any channel that has
  -- one (503) rather than accepting them unverified. Forwarders need it
  -- too: their credentials are stored under it.
  , envHttpManager :: Manager
  -- ^ Outbound HTTP for forwarders ('Notifier.Forward.Send').
  , envOrigins :: OriginOverrides
  -- ^ Test-only replacements for the targets' fixed hosts
  -- ('Notifier.Forward.Target.OriginOverrides').
  }

newEnv :: ConnectionPool -> Maybe String -> Maybe String -> Maybe ByteString -> Manager -> OriginOverrides -> Env
newEnv pool adminSecret adminSecretPrevious masterKey manager origins =
  Env
    { envDbPool = pool
    , envAdminSecret = adminSecret
    , envAdminSecretPrevious = adminSecretPrevious
    , envSecretsMasterKey = masterKey
    , envHttpManager = manager
    , envOrigins = origins
    }

-- | One 'runSqlPool' call is one transaction, same convention budgetz-core's
-- own @withDb@ establishes -- notifier has
-- only one pool to substitute, so there is no pool-selection wrapper to
-- mirror, just the transaction boundary itself.
withDb :: Env -> SqlPersistT IO a -> IO a
withDb env action = runSqlPool action (envDbPool env)

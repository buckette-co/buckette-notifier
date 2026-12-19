-- | The notifier's admin secret (@X-Notifier-Admin-Secret@), checked in one
-- place.
--
-- Two secrets can be accepted at once, so that the secret can be rotated
-- without an outage (@docs\/llm-admin.md@,
-- "Re-keying an instance"): @NOTIFIER_ADMIN_SECRET@ is the current one, and
-- the optional @NOTIFIER_ADMIN_SECRET_PREVIOUS@ is the one being retired,
-- accepted while control-plane's stored copy is moved to the new value. The
-- previous secret counts only while a current one is configured.
--
-- Two postures, kept as they were: the channel routes that predate the
-- forwarders let every caller through when no secret is configured
-- ('requireAdminOrUnconfigured'); the forwarder routes and the database
-- diagnostic refuse every caller then ('requireAdminConfigured').
module Notifier.AdminSecret
  ( AdminCheck (..)
  , checkAdminSecret
  , requireAdminOrUnconfigured
  , requireAdminConfigured
  ) where

import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Notifier.App (Env (..))
import Servant (Handler, ServerError (..), err403, throwError)

-- | What a presented secret is worth.
data AdminCheck
  = AdminNotConfigured
  -- ^ No @NOTIFIER_ADMIN_SECRET@ on this notifier.
  | AdminAccepted
  -- ^ The current secret, or the previous one during a rotation.
  | AdminRefused
  -- ^ A secret is configured and the caller sent another, or none.
  deriving stock (Show, Eq)

-- | The current secret, the previous one, and the header's value. Both
-- comparisons run in constant time and both always run.
checkAdminSecret :: Maybe String -> Maybe String -> Maybe Text -> AdminCheck
checkAdminSecret mCurrent mPrevious mPresented = case mCurrent of
  Nothing -> AdminNotConfigured
  Just current ->
    let presented = maybe BS.empty TE.encodeUtf8 mPresented
        matches s = not (null s) && constantTimeEq (TE.encodeUtf8 (T.pack s)) presented
        isCurrent = matches current
        isPrevious = maybe False matches mPrevious
     in if (isCurrent || isPrevious) && not (BS.null presented) then AdminAccepted else AdminRefused

constantTimeEq :: BS.ByteString -> BS.ByteString -> Bool
constantTimeEq a b
  | BS.length a /= BS.length b = False
  | otherwise = foldl' (\acc (x, y) -> acc + fromEnum (x `xor` y)) 0 (BS.zip a b) == 0

check :: Env -> Maybe Text -> AdminCheck
check env = checkAdminSecret (envAdminSecret env) (envAdminSecretPrevious env)

-- | The older admin routes: open when no secret is configured.
requireAdminOrUnconfigured :: Env -> Maybe Text -> Handler ()
requireAdminOrUnconfigured env mSecret = case check env mSecret of
  AdminRefused -> throwError invalidSecret
  _ -> pure ()

-- | __Fails closed__: with no secret configured, every call is refused.
requireAdminConfigured :: Env -> Maybe Text -> Handler ()
requireAdminConfigured env mSecret = case check env mSecret of
  AdminAccepted -> pure ()
  AdminRefused -> throwError invalidSecret
  AdminNotConfigured ->
    throwError err403 { errBody = "NOTIFIER_ADMIN_SECRET is not configured: this route is disabled" }

invalidSecret :: ServerError
invalidSecret = err403 { errBody = "invalid or missing X-Notifier-Admin-Secret" }

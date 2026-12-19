-- | One POST to a target, and what came of it.
--
-- __Nothing here may put a credential in a message.__ A Slack webhook URL
-- is the credential, and @http-client@'s exceptions show the request they
-- failed on, host and path included. So an exception is never shown: it is
-- reduced to a fixed description ('describeException'), and a response is
-- described by its status and the start of its body, which is the
-- target's text, not ours.
module Notifier.Forward.Send
  ( Outcome (..)
  , SendResult (..)
  , newForwardManager
  , sendMessage
  , sendTimeoutSeconds
  ) where

import Control.Exception (SomeException, fromException, try)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isPrint)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Client
  ( HttpException (..)
  , HttpExceptionContent (..)
  , Manager
  , ManagerSettings (..)
  , Request (..)
  , RequestBody (RequestBodyLBS)
  , httpLbs
  , parseRequest
  , responseBody
  , responseHeaders
  , responseStatus
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (hContentType, statusCode)
import Data.Scientific (toRealFloat)
import Notifier.Forward.Target (OriginOverrides, Target, sendUrl, withCredential)
import Text.Read (readMaybe)

data Outcome
  = Delivered
    -- ^ A 2xx.
  | Retry (Maybe Int)
    -- ^ No answer, or a 5xx; the target's @Retry-After@ in seconds, if any.
  | RateLimited (Maybe Int)
    -- ^ A 429, with its @Retry-After@.
  | Refused
    -- ^ Any other answer (a 4xx, or a redirect, which is not followed). Not
    -- retried: a revoked Slack webhook answers 404 @no_service@ for good.
  deriving stock (Show, Eq)

data SendResult = SendResult
  { srOutcome :: Outcome
  , srStatus  :: Maybe Int
  , srDetail  :: Text
    -- ^ Safe to store and show: see the module header.
  }

sendTimeoutSeconds :: Int
sendTimeoutSeconds = 10

-- | One manager per process, shared by the worker and the test route.
newForwardManager :: IO Manager
newForwardManager =
  newTlsManagerWith tlsManagerSettings
    { managerResponseTimeout = responseTimeoutMicro (sendTimeoutSeconds * 1_000_000) }

-- | POSTs a rendered body to a forwarder's target, with its credential (in
-- the URL, or for PagerDuty in the body: 'withCredential').
-- Redirects are not followed (@redirectCount = 0@): a 3xx is 'Refused'.
sendMessage :: Manager -> OriginOverrides -> Target -> Text -> Value -> IO SendResult
sendMessage manager overrides target credential body = do
  r <- try $ do
    req0 <- parseRequest (sendUrl overrides target credential)
    let req = req0
          { method = "POST"
          , requestHeaders = [(hContentType, "application/json")]
          , requestBody = RequestBodyLBS (Aeson.encode (withCredential target credential body))
          , redirectCount = 0
          , responseTimeout = responseTimeoutMicro (sendTimeoutSeconds * 1_000_000)
          }
    httpLbs req manager
  pure $ case r of
    Left e -> SendResult { srOutcome = exceptionOutcome e, srStatus = Nothing, srDetail = describeException e }
    Right resp ->
      let code = statusCode (responseStatus resp)
          headerRetryAfter = readMaybe . BS8.unpack =<< lookup "Retry-After" (responseHeaders resp)
          retryAfter = case (headerRetryAfter, bodyRetryAfter (responseBody resp)) of
            (Just h, Just b) -> Just (max h b)
            (h, b)           -> maybe b Just h
          outcome
            | code >= 200 && code < 300 = Delivered
            | code == 429 = RateLimited retryAfter
            | code >= 500 = Retry retryAfter
            | otherwise = Refused
      in SendResult
           { srOutcome = outcome
           , srStatus = Just code
           , srDetail = "HTTP " <> T.pack (show code) <> bodySnippet (responseBody resp)
           }

-- | Discord also says how long to wait in its 429's JSON body
-- (@{"retry_after": 1.5, ...}@, in seconds). Rounded up; anything else is
-- 'Nothing'.
bodyRetryAfter :: BSL.ByteString -> Maybe Int
bodyRetryAfter raw = case Aeson.decode (BSL.take 4096 raw) of
  Just (Object o) | Just (Number n) <- KeyMap.lookup "retry_after" o, n >= 0, n < 86400 ->
    Just (ceiling (toRealFloat n :: Double))
  _ -> Nothing

-- | A URL that does not parse is not going to parse next time either; any
-- other exception is a transport failure, worth a retry.
exceptionOutcome :: SomeException -> Outcome
exceptionOutcome e = case fromException e of
  Just (InvalidUrlException _ _) -> Refused
  _                              -> Retry Nothing

describeException :: SomeException -> Text
describeException e = case fromException e of
  Just (InvalidUrlException _ _) -> "the stored credential is not a valid URL"
  Just (HttpExceptionRequest _ content) -> case content of
    ResponseTimeout          -> "no answer within " <> T.pack (show sendTimeoutSeconds) <> "s"
    ConnectionTimeout        -> "connection timed out"
    ConnectionFailure _      -> "could not connect"
    TlsNotSupported          -> "TLS is not supported for this connection"
    InternalException _      -> "TLS or connection error"
    ConnectionClosed         -> "connection closed"
    _                        -> "transport error"
  Nothing -> "transport error"

-- | The start of the target's answer, printable characters only, e.g.
-- @": no_service"@.
bodySnippet :: BSL.ByteString -> Text
bodySnippet raw
  | T.null t  = ""
  | otherwise = ": " <> t
  where
    t = T.strip (T.filter isPrint (T.take 120 (TE.decodeUtf8Lenient (BSL.toStrict (BSL.take 480 raw)))))

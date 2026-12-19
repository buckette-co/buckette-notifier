-- | What the notifier says about itself to a caller who reached it with no
-- channel in hand: an unknown path or @GET \/@,
-- and the poll and live-feed refusal of a missing or wrong token.
--
-- The notifier is a public host (it answers any origin, and core delivers to
-- it from outside), so an agent may be handed only its host name. These
-- answers say what the service is, that a channel and its token come from the
-- account service's Console, and where the website is. They name no host of
-- a deployment: the website is a constant, like the link on control-plane's
-- 404 page, so a self-hosted notifier says nothing false and needs no
-- setting.
--
-- Two answers do not change, on purpose. @no such channel@ stays one answer
-- for a malformed id and an unknown one (see
-- 'Notifier.API.Definition.ChannelIdCapture': the channel id is the only
-- thing a delivery is authorized by). And the admin routes' 403 stays as it
-- is: that surface is for operators.
module Notifier.Wayfinding
  ( websiteUrl
  , serviceDescription
  , unknownRouteBody
  , pollTokenRefusal
  , unknownRouteMiddleware
  ) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Network.HTTP.Types (hContentType, status404)
import Network.Wai (Middleware, responseLBS, responseStatus, responseToStream)

-- | The product's website.
websiteUrl :: Text
websiteUrl = "https://buckette.co/"

-- | One sentence on what this service is and where a channel comes from.
serviceDescription :: Text
serviceDescription =
  "This is a buckette notifier: it receives buckette webhooks and callbacks \
  \for someone who cannot receive them directly (a CLI behind a NAT, a browser \
  \tab) and hands them back by long-poll (GET /ch/<channel>/poll) or live feed \
  \(GET /ch/<channel>/sse). A channel and its token are created for you in the \
  \buckette Console, or by buckette-cli listen; you do not call this service to \
  \get one."

-- | The body of a 404 for a path no route has, @GET \/@ included.
unknownRouteBody :: Value
unknownRouteBody = object
  [ "service" .= ("buckette notifier" :: Text)
  , "error" .= ("not_found" :: Text)
  , "message" .= serviceDescription
  , "website" .= websiteUrl
  ]

-- | The 401 of the poll and live-feed routes. It still starts with the text
-- it always had, for anything that matched on it.
pollTokenRefusal :: LBS.ByteString
pollTokenRefusal =
  "missing or invalid poll token: send the channel's token as \
  \Authorization: Bearer <token> (or ?token=<token> on the live feed). A \
  \channel and its token come from the buckette Console, which created this \
  \channel, or from buckette-cli listen. More: https://buckette.co/"

-- | Replaces the empty 404 servant answers for a path no route has with
-- 'unknownRouteBody', as JSON. A 404 with a body (a handler's own, such as
-- @no such channel@) is passed on unchanged, and so is every other status.
-- Only a 404 is read, and only to see whether its body is empty.
unknownRouteMiddleware :: Middleware
unknownRouteMiddleware app req respond = app req $ \res ->
  if responseStatus res /= status404
    then respond res
    else do
      body <- bodyOf res
      if LBS.null body
        then respond (responseLBS status404
                [(hContentType, "application/json; charset=utf-8")]
                (encode unknownRouteBody))
        else respond (responseLBS status404 (headersOf res) body)
  where
    headersOf res = let (_, hs, _) = responseToStream res in hs
    bodyOf res = do
      let (_, _, withBody) = responseToStream res
      acc <- newIORef mempty
      withBody $ \streaming ->
        streaming (\chunk -> modifyIORef' acc (<> chunk)) (pure ())
      toLazyByteString <$> readIORef acc

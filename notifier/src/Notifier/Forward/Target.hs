-- | The third-party targets a forwarder can send to, and the one rule that
-- keeps them safe: __no URL is ever taken from the caller as a URL__.
-- Each target has a
-- fixed host, and what the user pastes is checked against it before it is
-- stored. There is no generic-URL target: that is what buckette-core's own
-- webhooks, with destination verification, are for.
--
-- Nothing here knows about buckette's events; that is
-- 'Notifier.Forward.Buckette'.
module Notifier.Forward.Target
  ( Target (..)
  , targetToText
  , targetFromText
  , validateCredential
  , credentialHint
  , withCredential
  , spacingMicros
  , OriginOverrides (..)
  , noOverrides
  , sendUrl
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import Data.Text qualified as T

-- | Each target is a constructor here, a @CHECK@ value in the migrations
-- (004, widened by 005), a renderer and a default event set in
-- 'Notifier.Forward.Buckette'. Opsgenie would be one more.
data Target = TargetSlack | TargetDiscord | TargetPagerDuty
  deriving stock (Show, Eq, Ord, Bounded, Enum)

targetToText :: Target -> Text
targetToText TargetSlack     = "slack"
targetToText TargetDiscord   = "discord"
targetToText TargetPagerDuty = "pagerduty"

targetFromText :: Text -> Maybe Target
targetFromText t = lookup t [(targetToText x, x) | x <- [minBound .. maxBound]]

instance ToJSON Target where
  toJSON = String . targetToText

instance FromJSON Target where
  parseJSON = withText "Target" $ \t -> maybe
    (fail ("unknown forwarder target: " <> T.unpack t <> " (expected \"slack\", \"discord\" or \"pagerduty\")"))
    pure (targetFromText t)

slackPrefix :: Text
slackPrefix = "https://hooks.slack.com/services/"

-- | The two hosts Discord issues webhook URLs on.
discordPrefixes :: [Text]
discordPrefixes = ["https://discord.com/api/webhooks/", "https://discordapp.com/api/webhooks/"]

-- | PagerDuty Events API v2: one fixed URL, whatever the routing key.
pagerDutyOrigin :: Text
pagerDutyOrigin = "https://events.pagerduty.com"

pagerDutyPath :: Text
pagerDutyPath = "/v2/enqueue"

-- | Checks a credential for its target. 'Left' carries a message safe to
-- return to the caller: it describes the expected shape and never repeats
-- the value.
--
-- Slack: an incoming-webhook URL, exactly @https:\/\/hooks.slack.com\/services\/@
-- followed by path segments of letters, digits, @_@ and @-@ (what Slack
-- issues: @T…\/B…\/<token>@). No query, no fragment, no port, no userinfo,
-- no other host: any of those fails the prefix or the character check.
--
-- Discord: @https:\/\/discord.com\/api\/webhooks\/<id>\/<token>@ (or
-- @discordapp.com@), the id digits, the token letters, digits, @_@ and
-- @-@, nothing after it.
--
-- PagerDuty: an Events API v2 integration (routing) key, letters and
-- digits only (PagerDuty issues 32). It is not a URL: the notifier always
-- posts to @https:\/\/events.pagerduty.com\/v2\/enqueue@.
validateCredential :: Target -> Text -> Either Text Text
validateCredential TargetSlack raw =
  case T.stripPrefix slackPrefix cred of
    Nothing -> Left "a Slack credential must be an incoming-webhook URL starting with https://hooks.slack.com/services/"
    Just rest
      | T.length cred > 512 -> Left "this Slack webhook URL is too long"
      | null segments || any T.null segments ->
          Left "this Slack webhook URL has no path after /services/"
      | not (T.all pathChar rest) ->
          Left "a Slack webhook URL has only letters, digits, '_', '-' and '/' after /services/"
      | otherwise -> Right cred
      where segments = T.splitOn "/" rest
  where
    cred = T.strip raw
    pathChar c = alnum c || c == '_' || c == '-' || c == '/'
validateCredential TargetDiscord raw =
  case [rest | p <- discordPrefixes, Just rest <- [T.stripPrefix p cred]] of
    [] -> Left "a Discord credential must be a webhook URL starting with https://discord.com/api/webhooks/"
    rest : _
      | T.length cred > 512 -> Left "this Discord webhook URL is too long"
      | [whId, token] <- T.splitOn "/" rest
      , not (T.null whId), T.all isDigit whId
      , not (T.null token), T.all tokenChar token -> Right cred
      | otherwise ->
          Left "a Discord webhook URL is https://discord.com/api/webhooks/<id>/<token>, with nothing after the token"
  where
    cred = T.strip raw
    tokenChar c = alnum c || c == '_' || c == '-'
validateCredential TargetPagerDuty raw
  | T.length key < 20 || T.length key > 64 || not (T.all alnum key) =
      Left "a PagerDuty credential is an Events API v2 integration key (routing key): 32 letters and digits, not a URL"
  | otherwise = Right key
  where key = T.strip raw

alnum :: Char -> Bool
alnum c = isAsciiLower c || isAsciiUpper c || isDigit c

-- | What the Console shows in place of the credential: the host (or what
-- it is) and the last four characters.
credentialHint :: Target -> Text -> Text
credentialHint TargetSlack cred     = "hooks.slack.com/…" <> T.takeEnd 4 cred
credentialHint TargetDiscord cred   = "discord.com/…" <> T.takeEnd 4 cred
credentialHint TargetPagerDuty cred = "routing key …" <> T.takeEnd 4 cred

-- | Adds the credential to a rendered body, at send time: the outbox holds
-- no credential. Only PagerDuty carries it in the body (@routing_key@);
-- Slack's and Discord's are the URL.
withCredential :: Target -> Text -> Value -> Value
withCredential TargetPagerDuty cred (Object o) = Object (KeyMap.insert "routing_key" (String cred) o)
withCredential _ _ body = body

-- | The least time between two messages to one forwarder, from the
-- target's own limits: Slack takes about one a second per webhook, Discord
-- about 30 a minute, PagerDuty about 120 a minute per routing key.
spacingMicros :: Target -> Int
spacingMicros TargetSlack     = 1_000_000
spacingMicros TargetDiscord   = 2_000_000
spacingMicros TargetPagerDuty = 500_000

-- | Operator-set replacements for a target's fixed origin, read from the
-- environment at boot (@NOTIFIER_FORWARD_SLACK_ORIGIN@,
-- @NOTIFIER_FORWARD_DISCORD_ORIGIN@, @NOTIFIER_FORWARD_PAGERDUTY_ORIGIN@).
-- They exist so the test scripts can stand a fake target up on localhost; a
-- deployment leaves them unset. They never come from a caller: a credential
-- is still checked against the real host by 'validateCredential', and only
-- the origin it is sent to changes.
data OriginOverrides = OriginOverrides
  { ooSlack     :: Maybe Text
  , ooDiscord   :: Maybe Text
  , ooPagerDuty :: Maybe Text
  }

noOverrides :: OriginOverrides
noOverrides = OriginOverrides { ooSlack = Nothing, ooDiscord = Nothing, ooPagerDuty = Nothing }

-- | Where a validated credential is posted.
sendUrl :: OriginOverrides -> Target -> Text -> String
sendUrl overrides TargetSlack cred =
  case (ooSlack overrides, T.stripPrefix "https://hooks.slack.com" cred) of
    (Just origin, Just path) -> T.unpack (T.dropWhileEnd (== '/') origin <> path)
    _                        -> T.unpack cred
sendUrl overrides TargetDiscord cred =
  case (ooDiscord overrides, path) of
    (Just origin, Just p) -> T.unpack (T.dropWhileEnd (== '/') origin <> p)
    _                     -> T.unpack cred
  where
    path = case [p | host <- ["https://discord.com", "https://discordapp.com"], Just p <- [T.stripPrefix host cred]] of
      p : _ -> Just p
      []    -> Nothing
sendUrl overrides TargetPagerDuty _ =
  T.unpack (maybe pagerDutyOrigin (T.dropWhileEnd (== '/')) (ooPagerDuty overrides) <> pagerDutyPath)

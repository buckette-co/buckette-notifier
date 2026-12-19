{-# LANGUAGE LambdaCase #-}
-- | The per-bucket throttle on repeated refusals: a dry bucket under load sends one
-- @bucket.consume_shortfall@ per refused keyed request, and a Slack or
-- Discord channel that hears them all is unreadable exactly when it
-- matters. So, per forwarder, per bucket and per event:
--
--   * the first one is posted at once;
--   * the next is posted no earlier than 2 minutes after it, the one after
--     that 4 minutes after that one, then 8, 16, 32, and every 60 minutes
--     at most from there ('gapAfter');
--   * what arrives inside a gap is held back: not queued, only counted, and
--     the next message posted says how many and since when ('heldNote');
--   * 'quietPeriod' (15 minutes) without one resets the sequence, so the
--     next one is posted at once again, still carrying the count of any
--     held back before the quiet.
--
-- Which events: the four refusals ('throttledEvents'), for Slack and
-- Discord. They are the events whose rate is the request rate. The other
-- events in the default set fire once per crossing (low, critical,
-- depleted, overage, back to normal), per scheduler run (a discard, an
-- unspent warning) or per projection, so core already spaces them.
-- PagerDuty is not throttled: its dedup key folds repeats into one
-- incident, as it already does for bursts ("Notifier.Forward.Worker").
--
-- Everything here is pure; "Notifier.Forward.Ingress" reads and writes the
-- state ('Throttle') in the delivery's transaction, under the row's lock.
module Notifier.Forward.Throttle
  ( Throttle (..)
  , Decision (..)
  , Held (..)
  , throttledEvents
  , throttles
  , throttleBucket
  , decide
  , gapAfter
  , quietPeriod
  , forgetAfter
  , heldNote
  , previewHeld
  , throttleSummary
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Notifier.Forward.Target (Target (..))

-- | What is remembered for one forwarder, bucket and event.
data Throttle = Throttle
  { thSent       :: Int
    -- ^ Messages posted since the sequence last started (at least 1).
  , thLastSent   :: UTCTime
  , thLastSeen   :: UTCTime
    -- ^ The last event, posted or held back.
  , thHeld       :: Int
    -- ^ Held back since the last message posted.
  , thHeldSince  :: Maybe UTCTime
    -- ^ When the first of those arrived; 'Nothing' when 'thHeld' is 0.
  }
  deriving stock (Show, Eq)

-- | What the message posted now says about the ones held back before it.
data Held = Held
  { hCount :: Int
  , hSince :: UTCTime
  , hNextGap :: NominalDiffTime
    -- ^ How long until the next one may be posted.
  }
  deriving stock (Show, Eq)

data Decision
  = Post (Maybe Held)
    -- ^ Queue the message; with 'Just', it carries 'heldNote'.
  | Hold
    -- ^ Do not queue it; it is counted.
  deriving stock (Show, Eq)

-- | The events the throttle covers: the refusals.
throttledEvents :: [Text]
throttledEvents =
  [ "bucket.consume_shortfall"
  , "bucket.reserve_shortfall"
  , "bucket.claim_shortfall"
  , "bucket.transfer_shortfall"
  ]

-- | Whether a forwarder to this target throttles this event.
throttles :: Target -> Text -> Bool
throttles TargetPagerDuty _ = False
throttles _ ev = ev `elem` throttledEvents

-- | The bucket an envelope is about, the throttle's key with the forwarder
-- and the event. 'Nothing' (not throttled) when it names none.
throttleBucket :: Value -> Maybe Text
throttleBucket (Object o) = case KeyMap.lookup "bucket_id" o of
  Just (String t) | not (T.null t), T.length t <= 64, T.all (\c -> isHexDigit c || c == '-') t -> Just t
  _ -> Nothing
throttleBucket _ = Nothing

-- | The gap after the @n@th message of a sequence: 2, 4, 8, 16, 32
-- minutes, then 60.
gapAfter :: Int -> NominalDiffTime
gapAfter n = 60 * fromIntegral (min 60 (2 ^ min 6 (max 1 n) :: Int))

-- | No event for this long and the sequence starts again.
quietPeriod :: NominalDiffTime
quietPeriod = 15 * 60

-- | A state not touched for this long is deleted (a count still held back
-- then is never reported).
forgetAfter :: NominalDiffTime
forgetAfter = 24 * 3600

-- | The decision for an event arriving at @now@, and the state to keep.
decide :: UTCTime -> Maybe Throttle -> (Decision, Throttle)
decide now = \case
  Nothing -> (Post Nothing, start)
  Just t
    | diffUTCTime now (thLastSeen t) >= quietPeriod ->
        (Post (held t 1), start)
    | diffUTCTime now (thLastSent t) >= gapAfter (thSent t) ->
        let sent = thSent t + 1
        in (Post (held t sent), start {thSent = sent})
    | otherwise ->
        ( Hold
        , t { thLastSeen = now
            , thHeld = thHeld t + 1
            , thHeldSince = Just (maybe now id (thHeldSince t))
            }
        )
  where
    start = Throttle {thSent = 1, thLastSent = now, thLastSeen = now, thHeld = 0, thHeldSince = Nothing}
    held t sent = case thHeldSince t of
      Just since | thHeld t > 0 -> Just Held {hCount = thHeld t, hSince = since, hNextGap = gapAfter sent}
      _ -> Nothing

-- | The line a posted message carries about the ones held back, plain
-- text (the layout escapes it): "+12 more like this since 14:03 UTC, held
-- back: repeats for this bucket post at most every 8 min". The date is
-- added when it is not @now@'s.
heldNote :: UTCTime -> Held -> Text
heldNote now h =
  "+" <> tshow (hCount h) <> " more like this since " <> when_ <> ", held back: repeats for this bucket post at most every "
    <> minutes (hNextGap h)
  where
    when_
      | utctDay (hSince h) == utctDay now = T.pack (formatTime defaultTimeLocale "%H:%M UTC" (hSince h))
      | otherwise = T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M UTC" (hSince h))
    minutes d = let m = round (d / 60) :: Int in if m >= 60 then "hour" else tshow m <> " min"

-- | What the preview shows for a throttled event: the message as the first
-- repeat after a 2-minute gap would carry it, 12 held back.
previewHeld :: UTCTime -> Held
previewHeld now = Held {hCount = 12, hSince = addUTCTime (-110) now, hNextGap = gapAfter 2}

-- | The throttle in one sentence, for the preview.
throttleSummary :: Text
throttleSummary =
  "Repeats of this event for one bucket are throttled: the first is posted at once, the next after 2 minutes, \
  \then 4, 8, 16, 32, then at most one an hour; each message posted says how many were held back since the \
  \last one. 15 minutes without one starts again from the first."

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | The per-bucket throttle on repeated refusals: the decision
-- ('decide'), what it covers ('throttles'), and the line a posted message
-- carries ('heldNote', 'withHeldNote').
module Notifier.Forward.ThrottleSpec (spec) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.List (mapAccumL)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Test.Hspec

import Notifier.Forward.Buckette (Rendered (..), defaultEvents, render, withHeldNote)
import Notifier.Forward.Target (Target (..))
import Notifier.Forward.Throttle

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime (14 * 3600 + 3 * 60))

-- | Runs the decision over events arriving at these offsets (seconds after
-- 't0'), from no state.
run :: [NominalDiffTime] -> [Decision]
run offsets = snd (mapAccumL step Nothing offsets)
  where
    step st off = let (d, st') = decide (addUTCTime off t0) st in (Just st', d)

posted :: [Decision] -> Int
posted ds = length [() | Post _ <- ds]

minutes :: NominalDiffTime -> NominalDiffTime
minutes = (* 60)

spec :: Spec
spec = describe "Notifier.Forward.Throttle" $ do
  describe "decide" $ do
    it "posts the first event of a bucket at once, with no note" $
      run [0] `shouldBe` [Post Nothing]

    it "holds back what arrives inside the 2-minute gap" $
      run [0, 5, 10, 115] `shouldBe` [Post Nothing, Hold, Hold, Hold]

    it "posts after the gap with the count held back, since the first held" $
      last (run [0, 5, 10, 120]) `shouldBe`
        Post (Just Held {hCount = 2, hSince = addUTCTime 5 t0, hNextGap = minutes 4})

    it "doubles the gap: 2, 4, 8, 16, 32, then 60 minutes" $
      map gapAfter [1 .. 8] `shouldBe` map minutes [2, 4, 8, 16, 32, 60, 60, 60]

    it "posts 1 message for a bucket refused every 5 s for 90 s" $
      -- In a user walkthrough, two dry buckets, a keyed consume every 5 s to each,
      -- 26 Slack messages in 90 s. Now one per bucket.
      posted (run [0, 5 .. 90]) `shouldBe` 1

    it "posts a bucket that stays dry under load on the geometric sequence" $ do
      -- One refusal every 5 s for 3 hours: posts at 0, 2, 6, 14, 30, 62,
      -- 122 minutes (then 182, just past the end).
      let offsets = [0, 5 .. minutes 180]
          ds = run offsets
          at = [off | (off, Post _) <- zip offsets ds]
      at `shouldBe` map minutes [0, 2, 6, 14, 30, 62, 122]

    it "loses no event: each is posted, reported in a later message, or still held" $ do
      let offsets = [0, 5 .. minutes 180]
          ds = run offsets
          reported = sum [hCount h | Post (Just h) <- ds]
          final = foldl (\st off -> Just (snd (decide (addUTCTime off t0) st))) Nothing offsets
      posted ds + reported + maybe 0 thHeld final `shouldBe` length offsets

    it "starts again after a quiet period, still reporting the count held before it" $ do
      let ds = run [0, 10, 20, minutes 16]
      ds `shouldBe`
        [ Post Nothing, Hold, Hold
        , Post (Just Held {hCount = 2, hSince = addUTCTime 10 t0, hNextGap = minutes 2})
        ]

    it "a quiet period resets the gap to 2 minutes" $ do
      -- Run up to an 8-minute gap, go quiet for 15 minutes, come back.
      let back = minutes 6 + quietPeriod
          ds = run ([0, 5 .. minutes 6] <> [back, back + minutes 2])
      drop (length ds - 2) ds `shouldBe` [Post Nothing, Post Nothing]

    it "does not reset on a quiet shorter than the period" $ do
      let ds = run [0, minutes 1, minutes 1 + quietPeriod - 1]
      ds `shouldBe` [Post Nothing, Hold, Post (Just Held {hCount = 1, hSince = addUTCTime 60 t0, hNextGap = minutes 4})]

    it "holds an event that arrives before the last one posted (a clock behind)" $
      run [0, -30] `shouldBe` [Post Nothing, Hold]

  describe "throttles" $ do
    it "covers the four refusals for Slack and Discord" $
      [ (t, ev) | t <- [TargetSlack, TargetDiscord], ev <- defaultEvents t, throttles t ev ]
        `shouldBe` [ (t, ev) | t <- [TargetSlack, TargetDiscord], ev <- throttledEvents ]

    it "covers nothing for PagerDuty (its dedup key folds repeats)" $
      filter (throttles TargetPagerDuty) throttledEvents `shouldBe` []

    it "leaves the alerts and every other event alone" $
      filter (throttles TargetSlack) ["bucket.depleted", "bucket.critical_balance", "bucket.consumed", "bucket.replenish_discarded"]
        `shouldBe` []

  describe "throttleBucket" $ do
    it "keys on the envelope's bucket" $
      throttleBucket (object ["bucket_id" .= ("0b1c-ff" :: Text)]) `shouldBe` Just "0b1c-ff"
    it "gives nothing (not throttled) without a bucket" $ do
      throttleBucket (object ["event" .= ("bucket.consume_shortfall" :: Text)]) `shouldBe` Nothing
      throttleBucket (object ["bucket_id" .= ("<!channel>" :: Text)]) `shouldBe` Nothing

  describe "heldNote" $ do
    let h = Held {hCount = 12, hSince = t0, hNextGap = minutes 8}
    it "says how many, since when, and the gap now" $
      heldNote (addUTCTime 600 t0) h
        `shouldBe` "+12 more like this since 14:03 UTC, held back: repeats for this bucket post at most every 8 min"
    it "adds the date when it is another day" $
      heldNote (addUTCTime 86400 t0) h `shouldSatisfy` T.isInfixOf "since 2026-12-06 14:03 UTC"
    it "says an hour at the cap" $
      heldNote t0 h {hNextGap = gapAfter 9} `shouldSatisfy` T.isSuffixOf "at most every hour"

  describe "withHeldNote" $ do
    let shortfall = object
          [ "event" .= ("bucket.consume_shortfall" :: Text)
          , "tenant_id" .= ("00000000-0000-0000-0000-000000000000" :: Text)
          , "bucket_id" .= ("00000000-0000-0000-0000-000000000001" :: Text)
          , "timestamp" .= ("2026-12-06T14:03:00Z" :: Text)
          , "details" .= object ["shortfall" .= object ["pages" .= (20 :: Int)], "mode" .= ("strict" :: Text)]
          ]
        note = "+3 more like this since 14:03 UTC, held back: <!channel> @everyone"
        body t = maybe Null rBody (render t Nothing shortfall)
    it "adds a last context block to a Slack message, escaped" $ do
      let out = withHeldNote TargetSlack note (body TargetSlack)
          blocks = arr (key "blocks" out)
      length blocks `shouldBe` length (arr (key "blocks" (body TargetSlack))) + 1
      textOf out `shouldSatisfy` T.isInfixOf "+3 more like this"
      textOf out `shouldSatisfy` (not . T.isInfixOf "<!channel>")
    it "adds a last line to a Discord embed's description, escaped" $ do
      let out = withHeldNote TargetDiscord note (body TargetDiscord)
          d = case map (key "description") (arr (key "embeds" out)) of
            String s : _ -> s
            _ -> ""
      d `shouldSatisfy` T.isInfixOf "+3 more like this"
      d `shouldSatisfy` T.isInfixOf "\\@everyone"
    it "leaves a PagerDuty body alone" $ do
      let b = object ["event_action" .= ("trigger" :: Text)]
      withHeldNote TargetPagerDuty note b `shouldBe` b
    it "posts the same message otherwise" $
      isJust (render TargetSlack Nothing shortfall) `shouldBe` True
  where
    key k (Object o) = maybe Null id (KeyMap.lookup (Key.fromText k) o)
    key _ _ = Null
    arr (Array xs) = toList xs
    arr _ = []
    textOf = TE.decodeUtf8 . BSL.toStrict . encode

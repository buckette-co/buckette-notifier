{-# LANGUAGE LambdaCase #-}
-- | notifier-unit: forwarder templates,
-- without a database or a network. The ingress's behaviour on a template
-- is 'renderForwarder': what is queued, and what is recorded on the
-- forwarder.
module Main (main) where

import Control.Exception (evaluate)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (diffUTCTime, getCurrentTime)
import Test.Hspec

import Notifier.AdminSecretSpec qualified as AdminSecretSpec
import Notifier.ChannelTokenSpec qualified as ChannelTokenSpec
import Notifier.DB.PoolSpec qualified as PoolSpec
import Notifier.Forward.ThrottleSpec qualified as ThrottleSpec

import Notifier.Forward.Buckette (Rendered (..), consoleLink, defaultEvents, render, sendsEvent)
import Notifier.Forward.Target (Target (..))
import Notifier.Forward.Template
import Notifier.Types.Forwarders (PreviewResponse (..))
import TramajLibraries.Forwarder (ForwarderInfo (..), starterTemplate, forwarderWorkedExample)
import TramajLibraries.Forwarder.Samples (forwarderSamples, sampleFor)

main :: IO ()
main = hspec (spec >> PoolSpec.spec >> AdminSecretSpec.spec >> ChannelTokenSpec.spec >> ThrottleSpec.spec)

console :: Maybe Text
console = Just "https://console.buckette.co"

infoFor :: Target -> ForwarderInfo
infoFor t = forwarderInfo t "#ops" console

sample :: Text -> Value
sample ev = maybe (error ("no sample for " <> T.unpack ev)) id (sampleFor ev)

critical :: Value
critical = sample "bucket.critical_balance"

-- | A body as text, for "contains" checks.
bodyText :: Maybe Rendered -> Text
bodyText = maybe "" (TE.decodeUtf8 . BSL.toStrict . encode . rBody)

at :: [Text] -> Value -> Value
at [] v = v
at (k : ks) (Object o) = maybe Null (at ks) (KeyMap.lookup (Key.fromText k) o)
at (k : ks) (Array xs) = case reads (T.unpack k) of
  [(i, "")] | i < length xs -> at ks (toList xs !! i)
  _ -> Null
at _ _ = Null

-- | An envelope with these keys of its details replaced.
withDetails :: [(Text, Value)] -> Value -> Value
withDetails kvs = \case
  Object o | Just (Object d) <- KeyMap.lookup "details" o ->
    Object (KeyMap.insert "details" (Object (foldr (\(k, v) -> KeyMap.insert (Key.fromText k) v) d kvs)) o)
  v -> v

withoutDetails :: [Text] -> Value -> Value
withoutDetails ks = \case
  Object o | Just (Object d) <- KeyMap.lookup "details" o ->
    Object (KeyMap.insert "details" (Object (foldr (KeyMap.delete . Key.fromText) d ks)) o)
  v -> v

run :: Target -> Maybe Text -> Value -> IO Outcome
run t = renderForwarder evaluationBudgetMicros t (infoFor t)

spec :: Spec
spec = do
  describe "the budget" $ do
    it "gives a slow evaluation up as over its time budget" $ do
      let slow = Right (sum [1 .. 10 ^ (9 :: Int)] :: Integer) :: Either Text Integer
      t0 <- getCurrentTime
      r <- withinBudget evaluationBudgetMicros slow
      t1 <- getCurrentTime
      r `shouldSatisfy` \case
        Left m -> "over its time budget of 50 ms" `T.isInfixOf` m
        Right _ -> False
      diffUTCTime t1 t0 `shouldSatisfy` (< 1)
    it "reports an exception while forcing as a failure, not a crash" $ do
      r <- withinBudget evaluationBudgetMicros (Right (error "boom") :: Either Text Int)
      r `shouldSatisfy` either ("could not be evaluated" `T.isInfixOf`) (const False)
    it "runs the starters and the worked example well inside it" $ do
      let sources = forwarderWorkedExample : [s | Just s <- map starterTemplate ["slack", "discord", "pagerduty"]]
      mapM_ (\src -> do
               t0 <- getCurrentTime
               o <- run TargetSlack (Just src) critical
               t1 <- getCurrentTime
               oFailure o `shouldBe` Nothing
               diffUTCTime t1 t0 `shouldSatisfy` (< 0.05)) sources
    it "refuses a laid-out body over 16 KiB" $ do
      -- A field of 1000 '&' escapes to 5000 characters for Slack, cut to
      -- 1600: three such fields fit in 16 KiB, ten do not.
      let fields n = "{\"title\": \"t\", \"fields\": [" <> T.intercalate ", " (replicate n ("{\"name\": \"n\", \"value\": \"" <> T.replicate 1000 "&" <> "\"}")) <> "]}"
      small <- run TargetSlack (Just (fields 3)) critical
      oFailure small `shouldBe` Nothing
      big <- run TargetSlack (Just (fields 10)) critical
      oFailure big `shouldSatisfy` maybe False ("bytes once laid out; at most 16384" `T.isInfixOf`)
      fmap rBody (oRendered big) `shouldBe` fmap rBody (render TargetSlack console critical)

  describe "the fallback" $ do
    it "sends the built-in message and records the error when the template fails" $ do
      o <- run TargetSlack (Just "{\"titel\": \"typo\"}") critical
      oFailure o `shouldSatisfy` maybe False ("unknown key" `T.isInfixOf`)
      fmap rBody (oRendered o) `shouldBe` fmap rBody (render TargetSlack console critical)
    it "falls back on a parse error" $ do
      o <- run TargetDiscord (Just "{\"title\": ") critical
      oFailure o `shouldSatisfy` isJust
      fmap rBody (oRendered o) `shouldBe` fmap rBody (render TargetDiscord console critical)
    it "falls back when the budget is spent" $ do
      o <- renderForwarder 0 TargetSlack (infoFor TargetSlack) (Just forwarderWorkedExample) critical
      oFailure o `shouldSatisfy` maybe False ("time budget" `T.isInfixOf`)
      fmap rBody (oRendered o) `shouldBe` fmap rBody (render TargetSlack console critical)
    it "falls back on a reserved key in the tenant's bucket metadata" $ do
      let poisoned = case critical of
            Object o -> Object (KeyMap.insert "bucket_metadata" (object ["$sym" .= ("x" :: Text)]) o)
            v -> v
      o <- run TargetSlack (Just forwarderWorkedExample) poisoned
      oFailure o `shouldSatisfy` isJust
      oRendered o `shouldSatisfy` isJust
    it "keeps every failure message within 500 characters" $ do
      o <- run TargetSlack (Just (T.replicate 20000 "x")) critical
      oFailure o `shouldSatisfy` maybe False ((<= 500) . T.length)
    it "does not run the template for a PagerDuty resolve" $ do
      o <- run TargetPagerDuty (Just "{\"titel\": \"typo\"}") (sample "bucket.balance_recovered")
      oFailure o `shouldBe` Nothing
      fmap (at ["event_action"] . rBody) (oRendered o) `shouldBe` Just (String "resolve")

  describe "the layout keeps the notifier's envelope and escapes" $ do
    let mentions = "{\"title\": \"<!channel> @everyone\", \"text\": \"hi <!here> & <@U123> @everyone *bold*\", \"summary\": \"<!channel>\", \"fields\": [{\"name\": \"<!channel>\", \"value\": \"@here\"}], \"links\": [{\"label\": \"<!channel>\", \"url\": \"https://example.com/a(b)\"}, {\"label\": \"bad\", \"url\": \"javascript:alert(1)\"}]}"
    it "Slack: no control sequence survives, the bad link is dropped with a warning" $ do
      o <- run TargetSlack (Just mentions) critical
      oFailure o `shouldBe` Nothing
      let t = bodyText (oRendered o)
      t `shouldNotSatisfy` T.isInfixOf "<!channel>"
      t `shouldNotSatisfy` T.isInfixOf "<!here>"
      t `shouldNotSatisfy` T.isInfixOf "<@U123>"
      t `shouldNotSatisfy` T.isInfixOf "javascript:"
      t `shouldSatisfy` T.isInfixOf "<https://example.com/a(b)|&lt;!channel&gt;>"
      oWarning o `shouldSatisfy` maybe False ("dropped" `T.isInfixOf`)
    it "Discord: allowed_mentions stays empty and mentions are escaped" $ do
      o <- run TargetDiscord (Just mentions) critical
      let b = maybe Null rBody (oRendered o)
      at ["allowed_mentions", "parse"] b `shouldBe` Array mempty
      let t = bodyText (oRendered o)
      t `shouldNotSatisfy` T.isInfixOf "\"@everyone"
      t `shouldNotSatisfy` T.isInfixOf " @everyone"
      t `shouldSatisfy` T.isInfixOf "\\\\@everyone"
      at ["embeds", "0", "url"] b `shouldBe` String "https://example.com/a(b)"
      t `shouldSatisfy` T.isInfixOf "https://example.com/a%28b%29"
      at ["embeds", "0", "color"] b `shouldBe` Number 0xE01E5A
    it "PagerDuty: the dedup key, severity and action are the notifier's" $ do
      o <- run TargetPagerDuty (Just "{\"summary\": \"custom\", \"text\": \"body\", \"fields\": [{\"name\": \"severity\", \"value\": \"info\"}]}") critical
      let b = maybe Null rBody (oRendered o)
      at ["event_action"] b `shouldBe` String "trigger"
      at ["payload", "severity"] b `shouldBe` String "error"
      at ["payload", "summary"] b `shouldBe` String "custom"
      at ["payload", "custom_details", "message"] b `shouldBe` String "body"
      at ["payload", "custom_details", "event", "event"] b `shouldBe` String "bucket.critical_balance"
      at ["dedup_key"] b `shouldBe` String "buckette:7c1e2a4b-0d3f-4e5a-9b6c-1a2b3c4d5e6f:3f9d8c7b-6a5e-4d3c-8b2a-1f0e9d8c7b6a:tokens"
      at ["routing_key"] b `shouldBe` Null

  describe "the built-in message's Console link" $ do
    it "is the bucket's Console page" $
      consoleLink console critical `shouldBe` Just "https://console.buckette.co/console/7c1e2a4b-0d3f-4e5a-9b6c-1a2b3c4d5e6f/bucket/3f9d8c7b-6a5e-4d3c-8b2a-1f0e9d8c7b6a"
    it "appears on each target only with a Console URL" $ do
      let link = "https://console.buckette.co/console/"
      mapM_ (\t -> do
               bodyText (render t console critical) `shouldSatisfy` T.isInfixOf link
               bodyText (render t Nothing critical) `shouldNotSatisfy` T.isInfixOf link)
        [TargetSlack, TargetDiscord, TargetPagerDuty]
    it "is not built from an id that is not one" $ do
      let odd' = case critical of
            Object o -> Object (KeyMap.insert "bucket_id" (String "x|<!channel>") o)
            v -> v
      consoleLink console odd' `shouldBe` Nothing
    it "reads the Console URL from the forwarder's metadata, https only" $ do
      consoleUrlOf (object ["buckette/console-url" .= ("https://c.example/" :: Text)]) `shouldBe` Just "https://c.example"
      consoleUrlOf (object ["buckette/console-url" .= ("http://evil.example" :: Text)]) `shouldBe` Nothing
      consoleUrlOf (object []) `shouldBe` Nothing

  describe "the built-in message of bucket.depletion_projected" $ do
    let projected = sample "bucket.depletion_projected"
    it "says what is projected, the refill, and when each dimension runs out" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console projected)
      at ["blocks", "0", "text", "text"] b `shouldBe` String "📉 Projected to run out before the next refill"
      at ["blocks", "1", "text", "text"] b
        `shouldBe` String "*Nightly crawl*\nnext refill at 2026-10-23T00:00:00Z\n`tokens` runs out at 2026-10-22T15:30:00Z, 8 h 30 min before the refill"
      at ["text"] b `shouldBe` String "📉 Projected to run out before the next refill: Nightly crawl — tokens runs out at 2026-10-22T15:30:00Z, 8 h 30 min before the refill"
    it "leads PagerDuty's summary with the first dimension" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetPagerDuty console projected)
      at ["payload", "summary"] b `shouldSatisfy` \case
        String s -> "tokens runs out at 2026-10-22T15:30:00Z" `T.isInfixOf` s
        _ -> False

  describe "the wording a user walkthrough asked for" $ do
    let withKey k v = \case
          Object o -> Object (KeyMap.insert k v o)
          x -> x
        inDetails f = \case
          Object o -> Object (maybe o (\d -> KeyMap.insert "details" (f d) o) (KeyMap.lookup "details" o))
          x -> x
        transfer = sample "bucket.transferred"
        named = withKey "to_bucket_metadata" (object ["buckette/bucket-title" .= ("Harbor Insurance" :: Text)]) transfer
    it "names a transfer's destination by its title when the envelope carries it" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console named)
      at ["blocks", "1", "text", "text"] b `shouldSatisfy` \case
        String t -> "to bucket \x201CHarbor Insurance\x201D" `T.isInfixOf` t && not ("5a4b3c2d" `T.isInfixOf` t)
        _ -> False
      at ["text"] b `shouldBe` String "↔️ Budget was moved to another bucket: Nightly crawl — moved 200 tokens, 1,600 left, to bucket \x201CHarbor Insurance\x201D"
    it "falls back to the destination's id without a title" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console transfer)
      at ["text"] b `shouldBe` String "↔️ Budget was moved to another bucket: Nightly crawl — moved 200 tokens, 1,600 left, to bucket 5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d"
    it "writes a time with nanoseconds to the second" $ do
      let nano = inDetails (\case
            Object d -> Object (KeyMap.insert "short" (object ["tokens" .= object ["empty_at" .= ("2026-12-06T03:09:46.709751930979Z" :: Text), "seconds_before_refill" .= (1213 :: Int)]]) d)
            x -> x) (sample "bucket.depletion_projected")
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console nano)
      at ["blocks", "1", "text", "text"] b `shouldSatisfy` \case
        String t -> "`tokens` runs out at 2026-12-06T03:09:46Z, 20 min 13 s before the refill" `T.isInfixOf` t
        _ -> False

  describe "the built-in message of a claim event" $ do
    it "names the event in words and says what the claim was worth" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console (sample "claim.granted"))
      at ["blocks", "0", "text", "text"] b `shouldBe` String "✅ A claim was granted"
      at ["blocks", "1", "text", "text"] b `shouldBe` String "*Nightly crawl*\nworth 500 `credits`"
    it "adds the value to a claim's shortfall" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console (sample "bucket.claim_shortfall"))
      at ["blocks", "1", "text", "text"] b `shouldBe` String "*Nightly crawl*\nshort by 120 `tokens`\nworth 340 `credits`"
    it "names the claim by its title and groups the figures" $ do
      let titled = case sample "bucket.claim_shortfall" of
            Object o | Just (Object d) <- KeyMap.lookup "details" o ->
              Object (KeyMap.insert "details"
                (Object (KeyMap.insert "value" (object ["grant_eur" .= (2500 :: Int)])
                          (KeyMap.insert "metadata" (object ["buckette/title" .= ("Ana: thesis sweep" :: Text)]) d)))
                o)
            v -> v
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console titled)
      at ["blocks", "1", "text", "text"] b
        `shouldBe` String "*Nightly crawl*\nclaim \x201C\&Ana: thesis sweep\x201D\nshort by 120 `tokens`\nworth 2,500 `grant_eur`"

  describe "the built-in message of claim.expired says why" $ do
    let withoutNeverFits = case sample "claim.expired" of
          Object o | Just (Object d) <- KeyMap.lookup "details" o ->
            Object (KeyMap.insert "details" (Object (KeyMap.delete "never_fits" d)) o)
          v -> v
    it "names the target a claim that could never fit asked too much of" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console (sample "claim.expired"))
      at ["blocks", "0", "text", "text"] b `shouldBe` String "⌛ A queued claim gave up"
      at ["blocks", "1", "text", "text"] b
        `shouldBe` String "*Nightly crawl*\ncould never be granted: asked 500 `tokens` of \x201CNightly crawl\x201D, which can never pay more than 400 at once\nworth 340 `credits`"
    it "says a deadline that simply ran out" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console withoutNeverFits)
      at ["blocks", "1", "text", "text"] b `shouldBe` String "*Nightly crawl*\nits deadline passed\nworth 340 `credits`"
    it "says it in Discord too" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetDiscord console (sample "claim.expired"))
      encode b `shouldSatisfy` \t -> "could never be granted" `T.isInfixOf` TE.decodeUtf8 (BSL.toStrict t)

  describe "the built-in message of bucket.transfer_shortfall" $ do
    it "names the bucket the transfer was for, not only its source" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console (sample "bucket.transfer_shortfall"))
      at ["blocks", "1", "text", "text"] b
        `shouldBe` String "*Nightly crawl*\nshort by 120 `tokens`\nfor bucket `5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d`"
    it "puts it in PagerDuty's summary" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetPagerDuty console (sample "bucket.transfer_shortfall"))
      at ["payload", "summary"] b
        `shouldBe` String "Nightly crawl: A transfer was refused for lack of budget at its source — for bucket 5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d"

  describe "the built-in message of bucket.unspent_expiring" $ do
    it "says the projected loss it fired on, then what would go if nothing were spent" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console (sample "bucket.unspent_expiring"))
      at ["blocks", "1", "text", "text"] b
        `shouldBe` String "*Nightly crawl*\nresets at 2026-10-22T10:30:00Z\nat the recent rate, about 27.5 `tokens` would be discarded (9% of the dose)\nwould discard 40 `tokens` (carryover) if nothing were spent"
    it "puts the amount, not the reset time, in PagerDuty's summary" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetPagerDuty console (sample "bucket.unspent_expiring"))
      at ["payload", "summary"] b
        `shouldBe` String "Nightly crawl: Budget will be discarded at the next reset — at the recent rate, about 27.5 tokens would be discarded (9% of the dose)"

  describe "the built-in message of every event the forms offer" $ do
    let slack ev = maybe (fail "no message") (pure . rBody) (render TargetSlack console (sample ev))
        section b = case at ["blocks", "1", "text", "text"] b of
          String t -> T.lines t
          _ -> []
    it "has a headline in words and at least one fact, on every sample, for Slack and Discord" $
      mapM_ (\(ev, env) -> do
               b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console env)
               (ev, at ["blocks", "0", "text", "text"] b == String ("📣 " <> ev)) `shouldBe` (ev, False)
               (ev, length (section b) > 1) `shouldBe` (ev, True)
               d <- maybe (fail "no message") (pure . rBody) (render TargetDiscord console env)
               (ev, at ["embeds", "0", "title"] d == String ("📣 " <> ev)) `shouldBe` (ev, False))
        forwarderSamples
    it "says what a bid won, at what price in the auction's price unit, and its award bucket" $ do
      b <- slack "bid.won"
      at ["blocks", "0", "text", "text"] b `shouldBe` String "🏆 A bid won"
      section b `shouldBe`
        [ "*Nightly crawl*", "won 40 units at 2.5 `credits` a unit (bid 3.5 `credits`)"
        , "award bucket `5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d`", "by key `2b3c4d5e`" ]
      at ["text"] b `shouldBe` String "🏆 A bid won: Nightly crawl — won 40 units at 2.5 credits a unit (bid 3.5 credits)"
    it "says a bid's price in the auction's price unit, a unit or for the bucket" $ do
      placed <- slack "bid.placed"
      section placed `shouldSatisfy` elem "40 units at 3 `credits` a unit"
      outbid <- slack "bid.outbid"
      section outbid `shouldSatisfy` elem "bid 2 `credits` a unit, clearing price 2.5 `credits`"
      let sale = withDetails [("auction_kind", String "bucket"), ("units_awarded", Number 1), ("price_paid", Number 30), ("price", Number 40)] (sample "bid.won")
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console sale)
      section b `shouldSatisfy` elem "won the bucket for 30 `credits` (bid 40 `credits`)"
      let saleBid = withDetails [("auction_kind", String "bucket"), ("units", Number 1), ("remaining", Number 1)] (sample "bid.placed")
      c <- maybe (fail "no message") (pure . rBody) (render TargetSlack console saleBid)
      section c `shouldSatisfy` elem "3 `credits` for the bucket"
    it "says a bid's price as a bare number when the event has no price unit" $ do
      let old = withoutDetails ["price_unit", "auction_kind"] (sample "bid.won")
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console old)
      section b `shouldSatisfy` elem "won 40 units at 2.5 a unit (bid 3.5)"
    it "says a partial win is partial, and what the bid still wants" $ do
      let partial = withDetails [("outcome", String "partial"), ("remaining", Number 10)] (sample "bid.won")
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console partial)
      at ["blocks", "0", "text", "text"] b `shouldBe` String "🏆 A bid was partly filled"
      section b `shouldSatisfy` elem "10 units still wanted"
    it "says what a round awarded, at what price, in the auction's price unit" $ do
      b <- slack "auction.round_cleared"
      section b `shouldBe`
        [ "*Nightly crawl*", "round 12: 80 of 100 units awarded", "clearing price 2.5 `credits` a unit"
        , "proceeds 200 `credits`", "4 bids" ]
    it "says what a consume spent and what is left" $ do
      b <- slack "bucket.consumed"
      section b `shouldBe`
        [ "*Nightly crawl*", "consumed 1 `requests`, 39 left", "consumed 120.5 `tokens`, 179.5 left", "as class `batch`" ]
    it "says what a commit spent of its hold" $ do
      b <- slack "bucket.reservation_committed"
      section b `shouldBe`
        [ "*Nightly crawl*", "spent 350 `tokens` of 400 held", "hold `1c2d3e4f-5a6b-4c7d-8e9f-0a1b2c3d4e5f`", "as class `batch`" ]
    it "says what a commit booked past the line, and what the balance paid" $ do
      b <- slack "bucket.overrun"
      at ["blocks", "0", "text", "text"] b `shouldBe` String "🏃 A commit ran past the line"
      section b `shouldBe`
        [ "*Nightly crawl*", "past the line by 20 `credits`", "charged 35 `credits` of 30 held", "hold `1c2d3e4f-5a6b-4c7d-8e9f-0a1b2c3d4e5f`", "as class `batch`" ]
    it "escapes a freeze's reason, the tenant's own text" $ do
      let frozen = withDetails [("reason", String "<!channel> pay up")] (sample "bucket.frozen")
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console frozen)
      section b `shouldSatisfy` elem "reason: &lt;!channel&gt; pay up"
    it "leads PagerDuty's summary with the first fact" $ do
      b <- maybe (fail "no message") (pure . rBody) (render TargetPagerDuty console (sample "bid.won"))
      at ["payload", "summary"] b `shouldBe` String "Nightly crawl: A bid won — won 40 units at 2.5 credits a unit (bid 3.5 credits)"
    it "loses a line, not the message, on a key of another type than documented" $ do
      let odd' = withDetails [("units_awarded", String "forty")] (sample "bid.won")
      b <- maybe (fail "no message") (pure . rBody) (render TargetSlack console odd')
      section b `shouldBe` [ "*Nightly crawl*", "award bucket `5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d`", "by key `2b3c4d5e`" ]

  describe "the default event sets" $ do
    it "send bucket.depletion_projected on every target" $
      mapM_ (\t -> (t, sendsEvent t [] "bucket.depletion_projected") `shouldBe` (t, True)) [minBound .. maxBound]
    it "leave a forwarder that lists its events to what it lists" $
      mapM_ (\t -> (t, sendsEvent t ["bucket.critical_balance"] "bucket.depletion_projected") `shouldBe` (t, False)) [minBound .. maxBound]
    it "have a sample for every default event, so the built-in message is never the fallback" $
      mapM_ (\t -> mapM_ (\ev -> (t, ev, isJust (sampleFor ev)) `shouldBe` (t, ev, True)) (defaultEvents t)) [minBound .. maxBound :: Target]

  describe "the save check and the preview" $ do
    it "accepts the starters on their target's default events" $ do
      mapM_ (\(t, name) -> do
               let src = maybe (error "no starter") id (starterTemplate name)
               r <- saveCheck t (infoFor t) (defaultEvents t) src
               r `shouldBe` Right ())
        [(TargetSlack, "slack"), (TargetDiscord, "discord"), (TargetPagerDuty, "pagerduty")]
    it "names the sample a template fails on" $ do
      r <- saveCheck TargetSlack (infoFor TargetSlack) ["bucket.critical_balance", "bucket.replenish_discarded"]
             "{\"title\": \"x\", \"text\": $ctx.event.details.dimension}"
      r `shouldSatisfy` either ("bucket.replenish_discarded" `T.isInfixOf`) (const False)
    -- The samples count tokens; a tenant counts in its own dimensions.
    it "checks and previews a template reading the tenant's own dimension, but never fits a delivery" $ do
      let src = "{\"title\": \"short \" <> str($ctx.event.details.shortfall.min) <> \" min\"}"
      r <- saveCheck TargetSlack (infoFor TargetSlack) ["bucket.transfer_shortfall", "bucket.consume_shortfall"] src
      r `shouldBe` Right ()
      Just p <- preview TargetSlack (infoFor TargetSlack) (Just src) "bucket.transfer_shortfall"
      pvOk p `shouldBe` True
      fmap (at ["contents", "title"]) (pvContents p) `shouldBe` Just (String "short 120 min")
      let raw = maybe (error "no sample") id (sampleFor "bucket.transfer_shortfall")
      o <- renderForwarder evaluationBudgetMicros TargetSlack (infoFor TargetSlack) (Just src) raw
      oFailure o `shouldSatisfy` isJust
    it "previews a template's contents and body with a placeholder credential" $ do
      Just p <- preview TargetPagerDuty (infoFor TargetPagerDuty) (Just forwarderWorkedExample) "bucket.critical_balance"
      pvOk p `shouldBe` True
      pvError p `shouldBe` Nothing
      fmap (at ["routing_key"]) (pvBody p) `shouldBe` Just (String "<routing key>")
      fmap (at ["contents", "title"]) (pvContents p) `shouldBe` Just (String "Low on tokens: Nightly crawl")
    it "previews a refusal as a repeat carries it, with the throttle said" $ do
      Just p <- preview TargetSlack (infoFor TargetSlack) Nothing "bucket.consume_shortfall"
      pvThrottle p `shouldSatisfy` isJust
      maybe "" (TE.decodeUtf8 . BSL.toStrict . encode) (pvBody p) `shouldSatisfy` T.isInfixOf "+12 more like this since"
      Just q <- preview TargetSlack (infoFor TargetSlack) Nothing "bucket.critical_balance"
      pvThrottle q `shouldBe` Nothing
      Just d <- preview TargetPagerDuty (infoFor TargetPagerDuty) Nothing "bucket.critical_balance"
      pvThrottle d `shouldBe` Nothing
    it "previews the fallback when the template fails" $ do
      Just p <- preview TargetSlack (infoFor TargetSlack) (Just "{\"titel\": 1}") "bucket.low_balance"
      pvOk p `shouldBe` False
      pvContents p `shouldBe` Nothing
      pvBody p `shouldSatisfy` isJust
    it "has nothing to preview for an event without a sample" $ do
      p <- preview TargetSlack (infoFor TargetSlack) Nothing "bucket.nothing_like_it"
      isNothing p `shouldBe` True
    it "evaluates the test message on the first effective event's sample" $ do
      Just (b, failure) <- testMessage TargetSlack (infoFor TargetSlack) (Just forwarderWorkedExample) ["bucket.low_balance"]
      failure `shouldBe` Nothing
      _ <- evaluate b
      at ["text"] b `shouldBe` String "Low on tokens: Nightly crawl"

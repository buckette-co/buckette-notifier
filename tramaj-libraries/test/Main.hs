-- | tramaj-libraries-unit: the library list's contracts, the forwarder
-- context, decoder, save check, samples and starters, and the forwarder
-- corpus (@test\/forwarder-corpus.json@), which the Console's @spago test@
-- evaluates too.
module Main (main, caseOutcome, loadCorpus, Corpus (..), CorpusCase (..)) where

import Control.DeepSeq (force)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (forM, forM_, when)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, toJSON, withObject, (.:), (.:?), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Either (isLeft, isRight)
import Data.List (nub, sort)
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTimeNSec)
import Test.Hspec

import TramajLibraries.Dialect (templateOptions)
import TramajLibraries.Documents qualified as Docs
import TramajLibraries.Forwarder
import TramajLibraries.Forwarder.Samples
import TramajLibraries.Libraries
import Tramaj.Eval (Mode (..), Options (..))

main :: IO ()
main = hspec spec

-- | The title as the hosts read it, for these tests: the canonical key
-- only. The notifier passes @Notifier.Metadata.bucketTitle@, which also
-- reads the old prefix until 2026-11-10.
titleOf :: Value -> Maybe Text
titleOf = \case
  Object o | Just (String t) <- KeyMap.lookup "buckette/bucket-title" o, not (T.null (T.strip t)) -> Just (T.strip t)
  _ -> Nothing

slack :: ForwarderInfo
slack = ForwarderInfo {fiTarget = "slack", fiLabel = "#ops-alerts", fiConsoleUrl = Just "https://console.buckette.co"}

-- | The events of the notifier's default sets, union over the targets, in
-- @Notifier.Forward.Buckette.defaultEvents@' order.
-- @scripts\/check-forwarder-samples.py@ checks the samples against the
-- notifier's source itself; this list only pins the order here.
defaultEventsUnion :: [Text]
defaultEventsUnion =
  [ "bucket.low_balance"
  , "bucket.critical_balance"
  , "bucket.depleted"
  , "bucket.overage"
  , "bucket.overage_cleared"
  , "bucket.balance_recovered"
  , "bucket.unspent_expiring"
  , "bucket.replenish_discarded"
  , "bucket.consume_shortfall"
  , "bucket.reserve_shortfall"
  , "bucket.claim_shortfall"
  , "bucket.transfer_shortfall"
  , "bucket.depletion_projected"
  ]

-- | The events with a sample that no default set holds: a forwarder sends
-- them only when it lists them. Their samples follow the defaults', in the
-- order of @docs/events.md@'s Index: every delivered event but
-- @webhook.test@ has one, which
-- @scripts\/check-forwarder-samples.py@ checks against the page.
listedOnlyEvents :: [Text]
listedOnlyEvents =
  [ "bucket.created"
  , "bucket.consumed"
  , "bucket.transferred"
  , "bucket.split"
  , "bucket.reclaimed"
  , "bucket.deleted"
  , "bucket.decommissioned"
  , "bucket.archived"
  , "bucket.frozen"
  , "bucket.unfrozen"
  , "bucket.replenished"
  , "bucket.poll_failed"
  , "bucket.overflow"
  , "bucket.reserved"
  , "bucket.reservation_grown"
  , "bucket.reservation_committed"
  , "bucket.overrun"
  , "bucket.reservation_cancelled"
  , "bucket.reservation_released"
  , "bucket.reservation_expired"
  , "bucket.resources_available"
  , "bucket.consume_expired"
  , "bucket.reserve_expired"
  , "bucket.transfer_expired"
  , "claim.granted"
  , "claim.resources_available"
  , "claim.expired"
  , "claim.cancelled"
  , "claim.reserved"
  , "claim.reservation_available"
  , "claim.reservation_expired"
  , "claim.reservation_cancelled"
  , "auction.round_cleared"
  , "bid.placed"
  , "bid.changed"
  , "bid.cancelled"
  , "bid.expired"
  , "bid.won"
  , "bid.outbid"
  ]

-- | The events whose envelope has no @bucket_metadata@, as core sends them:
-- @bucket.decommissioned@ fires once the bucket's row is gone.
untitledEvents :: [Text]
untitledEvents = ["bucket.decommissioned"]

-- | Every event with a sample, in the file's order.
sampledEvents :: [Text]
sampledEvents = defaultEventsUnion <> listedOnlyEvents

contextOf :: ForwarderInfo -> Text -> Value
contextOf info ev = maybe Null (forwarderContext info titleOf) (sampleFor ev)

evaluated :: Text -> Value -> Either TemplateFailure Decoded
evaluated source ctx = parseTemplate source >>= \p -> evaluateContents p ctx

-- | The contents or the failure code.
outcome :: Either TemplateFailure Decoded -> Value
outcome = either (\f -> object ["error" .= templateFailureCode f]) toJSON

-- | The 'Right', or a failed expectation saying what the 'Left' was.
right :: Show e => Either e a -> IO a
right = either (\e -> expectationFailure ("expected a Right, got " <> show e) >> fail "unreachable") pure

field :: Text -> Value -> Value
field k = \case
  Object o -> maybe Null id (KeyMap.lookup (Key.fromText k) o)
  _ -> Null

spec :: Spec
spec = do
  librariesSpec
  dialectSpec
  samplesSpec
  contextSpec
  decoderSpec
  saveCheckSpec
  startersSpec
  corpusSpec
  documentsCorpusSpec

-- ─── Libraries ──────────────────────────────────────────────────────────────

librariesSpec :: Spec
librariesSpec = describe "the library list" $ do
  it "parses into a table" $
    either id (const []) templateLibraryTable `shouldBe` []

  it "holds the eleven libraries, each once, under the namespace" $ do
    map tlName templateLibraries
      `shouldBe` [ "buckette/logo"
                 , "buckette/open-bucket"
                 , "buckette/console"
                 , "buckette/consumption-bars"
                 , "buckette/status-dot"
                 , "buckette/replenish-bucket"
                 , "buckette/freeze-bucket"
                 , "buckette/garden"
                 , "buckette/projectz/slots-per-feature"
                 , "buckette/projectz/usage-by-class"
                 , "buckette/projectz/burndown"
                 ]
    filter (not . T.isPrefixOf templateLibraryNamespace) (map tlName templateLibraries) `shouldBe` []

  it "declares the action keys each one emits" $
    forM_ templateLibraries $ \l -> (tlName l, libraryActionKeys l) `shouldBe` (tlName l, Right (tlActions l))

  it "has no comment in any source (the Console parses them too)" $
    filter (T.isInfixOf "--" . tlSource) templateLibraries `shouldBe` []

  -- The Console fetches the list from control-plane's GET /lib/tramaj,
  -- which serves 'templateLibraries' as JSON. Its spago test cannot fetch,
  -- so it reads this file instead, and this case keeps the file equal to
  -- what the route serves. To regenerate: the failure prints the encoding.
  it "is what test/libraries.json holds (the Console's spago test reads it)" $ do
    bytes <- loadTestFile "libraries.json"
    let held = eitherDecodeStrict bytes :: Either String [TemplateLibrary]
    when (held /= Right templateLibraries) $
      expectationFailure ("test/libraries.json is out of date; it should hold:\n" <> BLC.unpack (encode templateLibraries))

  describe "buckette/console" $ do
    let importing = "import(\"buckette/console\", {\"console\": $ctx.console, \"event\": $ctx.event})"
        render source ctx = outcome (evaluated source ctx)
        textOf = field "text" . field "contents"
    it "reads both of its parameters: leaving one out is an error naming the library" $ do
      let only k = "{\"text\": str([import(\"buckette/console\", {\"" <> k <> "\": $ctx." <> k <> "}).rendered])}"
      forM_ ["console", "event"] $ \k ->
        render (only k) (contextOf slack "bucket.depleted") `shouldBe` object ["error" .= ("InLibrary" :: Text)]
    it "gives null for every URL when the Console URL is missing" $ do
      let ctx = contextOf slack {fiConsoleUrl = Nothing} "bucket.depleted"
          source = "@c = " <> importing <> "\n{\"text\": str([$c.rendered, $c.vals.bucket-url, $c.vals.tenant-url, $c.vals.bucket-url-of(\"b\")])}"
      textOf (render source ctx) `shouldBe` String "[null,null,null,null]"
    it "gives null for the bucket's page when the event names no bucket" $ do
      let ctx = forwarderContext slack titleOf (object ["event" .= ("bucket.x" :: Text), "tenant_id" .= ("t" :: Text)])
          source = "@c = " <> importing <> "\n{\"text\": str([$c.vals.bucket-url, $c.vals.tenant-url])}"
      textOf (render source ctx) `shouldBe` String "[null,\"https://console.buckette.co/console/t\"]"

-- ─── Dialect ────────────────────────────────────────────────────────────────

dialectSpec :: Spec
dialectSpec = describe "the dialect" $
  it "is concrete mode with the arithmetic profile" $
    (optMode templateOptions, optArithmetic templateOptions) `shouldBe` (Concrete, True)

-- ─── Samples ────────────────────────────────────────────────────────────────

samplesSpec :: Spec
samplesSpec = describe "the samples" $ do
  it "hold one envelope per default event, in order, then the listed-only events" $
    map fst forwarderSamples `shouldBe` sampledEvents

  it "are whole envelopes, with a title (where core sends one) and the integrations webhook's metadata" $
    forM_ forwarderSamples $ \(ev, s) -> do
      forM_ ["tenant_id", "bucket_id", "timestamp"] $ \k -> (ev, k, field k s /= Null) `shouldBe` (ev, k, True)
      (ev, titleOf (field "bucket_metadata" s)) `shouldBe` (ev, if ev `elem` untitledEvents then Nothing else Just "Nightly crawl")
      (ev, field "webhook_metadata" s /= Null) `shouldBe` (ev, True)

  it "include a fractional amount, so that real(...) matters in a preview" $
    [ev | (ev, s) <- forwarderSamples, Number n <- [field "amount" (field "details" s)], n /= fromInteger (round n)]
      `shouldSatisfy` (not . null)

  it "serve the file they are read from" $
    BS.length forwarderSamplesFile `shouldSatisfy` (> 0)

  -- 'fitSample' recognises an amounts map by its keys: a sample that
  -- counts in a new dimension needs it in 'sampleDimensions', and a map of
  -- numbers that is not amounts must not look like one.
  it "count in sampleDimensions, every one of them, and nothing else is a map of numbers" $ do
    let numberMaps = concatMap (numericMaps . snd) forwarderSamples
        keysOf = map Key.toText . KeyMap.keys
        others = nub [keysOf m | m <- numberMaps, not (all (`elem` sampleDimensions) (keysOf m))]
    others `shouldBe` [["subtree_size"]]
    sort (nub (concatMap keysOf numberMaps)) `shouldBe` sort ("subtree_size" : sampleDimensions)

-- ─── Context ────────────────────────────────────────────────────────────────

contextSpec :: Spec
contextSpec = describe "the context" $ do
  let envelope = maybe Null id (sampleFor "bucket.critical_balance")
      ctx = forwarderContext slack titleOf envelope
  it "holds the envelope without the webhook's or a callback's metadata" $ do
    let withCallback = case envelope of
          Object o -> Object (KeyMap.insert "callback_metadata" (object ["k" .= ("v" :: Text)]) o)
          other -> other
        event = field "event" (forwarderContext slack titleOf withCallback)
    field "webhook_metadata" event `shouldBe` Null
    field "callback_metadata" event `shouldBe` Null
    field "details" event `shouldBe` field "details" envelope
    field "bucket_metadata" event `shouldBe` field "bucket_metadata" envelope
  it "holds the bucket's id and title, the forwarder, the Console URL and the details' entries, and nothing else" $ do
    sort (case ctx of Object o -> map Key.toText (KeyMap.keys o); _ -> []) `shouldBe` ["bucket", "console", "entries", "event", "forwarder"]
    field "entries" ctx `shouldBe` detailsEntries (field "details" envelope)
    field "bucket" ctx `shouldBe` object ["id" .= field "bucket_id" envelope, "title" .= ("Nightly crawl" :: Text)]
    field "forwarder" ctx `shouldBe` object ["target" .= ("slack" :: Text), "label" .= ("#ops-alerts" :: Text)]
    field "console" ctx `shouldBe` object ["url" .= ("https://console.buckette.co" :: Text)]
  it "has a null title and URL when there are none" $ do
    let bare = forwarderContext slack {fiConsoleUrl = Nothing} titleOf (object ["event" .= ("bucket.x" :: Text)])
    field "bucket" bare `shouldBe` object ["id" .= Null, "title" .= Null]
    field "console" bare `shouldBe` object ["url" .= Null]

  describe "detailsEntries" $ do
    let entry k v = object ["key" .= (k :: Text), "value" .= (v :: Value)]
    it "lists every object by its path, its keys in order, and enters no array" $
      detailsEntries
        (object
          [ "amount" .= (3 :: Int)
          , "value" .= object ["credits" .= (500 :: Int), "a" .= (1.5 :: Double)]
          , "expiring" .= object ["carryover" .= object ["tokens" .= (40 :: Int)]]
          , "grants" .= [object ["x" .= object ["y" .= (1 :: Int)]]]
          ])
        `shouldBe` object
          [ "value" .= [entry "a" (toJSON (1.5 :: Double)), entry "credits" (toJSON (500 :: Int))]
          , "expiring" .= [entry "carryover" (object ["tokens" .= (40 :: Int)])]
          , "expiring.carryover" .= [entry "tokens" (toJSON (40 :: Int))]
          ]
    it "lists an object whose key holds a dot, and does not enter it" $
      detailsEntries (object ["m" .= object ["a.b" .= object ["c" .= (1 :: Int)]]])
        `shouldBe` object ["m" .= [entry "a.b" (object ["c" .= (1 :: Int)])]]
    it "is empty for details that are not an object" $ do
      detailsEntries Null `shouldBe` object []
      detailsEntries (toJSON [1 :: Int]) `shouldBe` object []

  describe "normaliseConsoleUrl" $ do
    it "keeps an https URL, without its trailing slashes" $ do
      normaliseConsoleUrl "https://console.buckette.co/" `shouldBe` Just "https://console.buckette.co"
      normaliseConsoleUrl " https://console.buckette.co//" `shouldBe` Just "https://console.buckette.co"
      normaliseConsoleUrl "https://example.com:8443/app" `shouldBe` Just "https://example.com:8443/app"
    it "keeps http only on localhost and 127.0.0.1" $ do
      normaliseConsoleUrl "http://localhost:8091/" `shouldBe` Just "http://localhost:8091"
      normaliseConsoleUrl "http://127.0.0.1" `shouldBe` Just "http://127.0.0.1"
      normaliseConsoleUrl "http://console.buckette.co" `shouldBe` Nothing
      normaliseConsoleUrl "http://localhost.evil.example" `shouldBe` Nothing
    it "refuses anything else" $
      forM_ ["", "https://", "ftp://x", "javascript:alert(1)", "https://a b", "https://a|b", "https://a<b"] $ \u ->
        (u, normaliseConsoleUrl u) `shouldBe` (u, Nothing)

-- ─── Decoder ────────────────────────────────────────────────────────────────

decoderSpec :: Spec
decoderSpec = describe "decodeContents" $ do
  let decode = decodeContents (Just "https://console.buckette.co")
  it "cuts at the limit, the ellipsis included" $ do
    d <- right (decode (object ["text" .= T.replicate 3100 "a"]))
    fmap T.length (cText (dContents d)) `shouldBe` Just 3000
    fmap (T.takeEnd 1) (cText (dContents d)) `shouldBe` Just "…"
  it "cuts field names and values and link labels" $ do
    d <-
      right . decode $
            object
              [ "text" .= ("x" :: Text)
              , "fields" .= [object ["name" .= T.replicate 200 "n", "value" .= T.replicate 2000 "v"]]
              , "links" .= [object ["label" .= T.replicate 200 "l", "url" .= ("https://buckette.co" :: Text)]]
              ]
    map (T.length . fieldName) (cFields (dContents d)) `shouldBe` [100]
    map (T.length . fieldValue) (cFields (dContents d)) `shouldBe` [1000]
    map (T.length . linkLabel) (cLinks (dContents d)) `shouldBe` [100]
  it "drops a link longer than its limit rather than cutting it" $ do
    d <- right (decode (object ["text" .= ("x" :: Text), "links" .= [object ["label" .= ("l" :: Text), "url" .= ("https://buckette.co/" <> T.replicate 2000 "a")]]]))
    cLinks (dContents d) `shouldBe` []
    length (dDroppedLinks d) `shouldBe` 1
  it "keeps an http link only while the Console URL is http" $ do
    let links = object ["text" .= ("x" :: Text), "links" .= [object ["label" .= ("l" :: Text), "url" .= ("http://localhost:8091/x" :: Text)]]]
    fmap (length . cLinks . dContents) (decodeContents (Just "http://localhost:8091") links) `shouldBe` Right 1
    fmap (length . cLinks . dContents) (decodeContents (Just "https://console.buckette.co") links) `shouldBe` Right 0
    fmap (length . cLinks . dContents) (decodeContents Nothing links) `shouldBe` Right 0

-- ─── Save check ─────────────────────────────────────────────────────────────

saveCheckSpec :: Spec
saveCheckSpec = describe "checkTemplate" $ do
  let check = checkTemplate slack titleOf
  it "accepts a template that gives contents on every sample of the events" $
    check defaultEventsUnion "{\"text\": $ctx.event.event}" `shouldSatisfy` isRight
  it "refuses a template over 16 KiB, before parsing it" $
    fmap (const ()) (check [] ("\"" <> T.replicate 16384 "a" <> "\""))
      `shouldBe` Left (SaveRefusal Nothing (TemplateTooLarge 16386))
  it "counts the size in UTF-8 bytes" $
    check [] ("\"" <> T.replicate 8192 "é" <> "\"") `shouldSatisfy` isLeft
  it "refuses a template that does not parse, with line and column" $
    case check [] "{\"text\": " of
      Left (SaveRefusal Nothing (TemplateParseFailed m)) -> m `shouldSatisfy` T.isPrefixOf "1:"
      other -> expectationFailure ("expected a parse refusal, got " <> show (fmap (const ()) other))
  it "names the first sample it fails on" $ do
    -- Only the shortfall has details.mode.
    let source = "{\"text\": $ctx.event.details.dimension}"
    fmap (const ()) (check ["bucket.low_balance", "bucket.consume_shortfall"] source)
      `shouldSatisfy` \case
        Left r -> srEvent r == Just "bucket.consume_shortfall" && templateFailureCode (srFailure r) == "PathNotFound"
        Right _ -> False
    either saveRefusalMessage (const "") (check ["bucket.consume_shortfall"] source)
      `shouldSatisfy` T.isPrefixOf "on the sample bucket.consume_shortfall: "
  -- A tenant counts in its own dimensions; the samples count tokens.
  it "accepts a template that reads the tenant's own dimension where the sample counts another" $ do
    check ["bucket.transfer_shortfall", "bucket.consume_shortfall"] "{\"text\": \"short \" <> str($ctx.event.details.shortfall.min) <> \" min\"}"
      `shouldSatisfy` isRight
    check ["bucket.low_balance", "bucket.overage"] "@d = $ctx.event.details\n{\"text\": str($d.balance.min) <> str($d.balance.gpu_min)}"
      `shouldSatisfy` isRight
    check ["claim.granted"] "{\"text\": str(map($ctx.event.details.grants, (g) => $g.cgConsumed.min))}"
      `shouldSatisfy` isRight
  it "still refuses a wrong field above the amounts, and a key under a map that is not amounts" $ do
    check ["bucket.transfer_shortfall"] "{\"text\": str($ctx.event.details.shortfal.min)}"
      `shouldSatisfy` \case
        Left r -> templateFailureCode (srFailure r) == "PathNotFound"
        Right _ -> False
    check ["bucket.decommissioned"] "{\"text\": str($ctx.event.details.min)}" `shouldSatisfy` isLeft
    check ["bucket.transfer_shortfall"] "{\"text\": str($ctx.event.details.to_bucket.min)}" `shouldSatisfy` isLeft
  it "fits a sample with the dimensions read, at the amount the map shows, and says which" $ do
    let raw = maybe Null id (sampleFor "bucket.transfer_shortfall")
        (fitted, added) = fitSampleToTemplate slack titleOf "{\"text\": str($ctx.event.details.shortfall.min) <> str($ctx.event.details.requested.gpu)}" raw
    added `shouldBe` ["min", "gpu"]
    field "min" (field "shortfall" (field "details" fitted)) `shouldBe` Number 120
    field "gpu" (field "requested" (field "details" fitted)) `shouldBe` Number 500
    field "tokens" (field "shortfall" (field "details" fitted)) `shouldBe` Number 120
    fitSampleToTemplate slack titleOf "{\"text\": $ctx.event.event}" raw `shouldBe` (raw, [])
    fitSampleToTemplate slack titleOf "{\"text\": " raw `shouldBe` (raw, [])
  it "skips an event with no sample, and so cannot refuse on one" $
    check ["webhook.test"] "{\"text\": $ctx.event.details.nope}" `shouldSatisfy` isRight
  it "keeps every failure message within 500 characters" $
    case check [] (T.replicate 400 "{\"text\": ") of
      Left r -> T.length (saveRefusalMessage r) `shouldSatisfy` (<= 500)
      Right _ -> expectationFailure "expected a refusal"

-- ─── Starters ───────────────────────────────────────────────────────────────

startersSpec :: Spec
startersSpec = describe "the starter templates" $ do
  it "exist for the three targets" $
    map fst starterTemplates `shouldBe` ["slack", "discord", "pagerduty"]

  it "pass the save check on every sample, with and without a Console URL" $
    forM_ starterTemplates $ \(target, source) ->
      forM_ [Just "https://console.buckette.co", Nothing] $ \url -> do
        let info = slack {fiTarget = target, fiConsoleUrl = url}
        (target, url, fmap (const ()) (checkTemplate info titleOf sampledEvents source)) `shouldBe` (target, url, Right ())

  it "lead with the headline and link to the bucket" $
    forM_ starterTemplates $ \(target, source) ->
      forM_ forwarderSamples $ \(ev, _) -> do
        d <- right (evaluated source (contextOf slack {fiTarget = target} ev))
        let c = dContents d
        let subject = if ev `elem` untitledEvents then "bucket " else "Nightly crawl"
        (target, ev, maybe False (T.isInfixOf subject) (cText c)) `shouldBe` (target, ev, True)
        (target, ev, map linkLabel (cLinks c)) `shouldBe` (target, ev, ["Open in buckette"])
        (target, ev, isJust (cTitle c) || isJust (cSummary c)) `shouldBe` (target, ev, True)
        -- Every event in words, never its name.
        (target, ev, any (T.isInfixOf ev) (catMaybes [cTitle c, cSummary c])) `shouldBe` (target, ev, False)

  it "fit the 50 ms budget with room to spare (mean of 200 runs under 5 ms)" $ do
    timings <- forM (("worked example", forwarderWorkedExample) : starterTemplates) $ \(name, source) -> do
      program <- right (parseTemplate source)
      -- A different label per run, so that no run reuses another's result.
      let run i = evaluate (force (outcome (evaluateContents program (contextOf slack {fiLabel = T.pack (show i)} "bucket.balance_recovered"))))
      _ <- run (0 :: Int)
      t0 <- getMonotonicTimeNSec
      mapM_ run [1 .. 200 :: Int]
      t1 <- getMonotonicTimeNSec
      let meanMicros = fromIntegral (t1 - t0) / 200 / 1000 :: Double
      pure (name, meanMicros)
    forM_ timings $ \(name, micros) -> do
      putStrLn ("      " <> T.unpack name <> ": " <> show (fromIntegral (round (micros * 10) :: Int) / 10 :: Double) <> " µs per evaluation")
      when (micros > 5000) $ expectationFailure (T.unpack name <> " takes over 5 ms")

-- ─── The corpus ─────────────────────────────────────────────────────────────

data CorpusCase = CorpusCase
  { ccName :: Text
  , ccSource :: Text
  , ccSample :: Text
  , ccConsoleUrl :: Maybe (Maybe Text)
  -- ^ Present (null included) or not.
  , ccBucketMetadata :: Maybe Value
  , ccStarter :: Maybe Text
  , ccExample :: Maybe Text
  , ccExpect :: Value
  }

data Corpus = Corpus
  { cForwarder :: (Text, Text)
  , cConsoleUrl :: Maybe Text
  , cCases :: [CorpusCase]
  }

parseCorpus :: Value -> Parser Corpus
parseCorpus = withObject "corpus" $ \o -> do
  fwd <- o .: "forwarder"
  forwarder <- withObject "forwarder" (\f -> (,) <$> f .: "target" <*> f .: "label") fwd
  Corpus forwarder <$> o .: "consoleUrl" <*> (o .: "cases" >>= traverse parseCase)
  where
    parseCase = withObject "case" $ \c ->
      CorpusCase
        <$> c .: "name"
        <*> c .: "source"
        <*> c .: "sample"
        <*> (if KeyMap.member "consoleUrl" c then Just <$> c .: "consoleUrl" else pure Nothing)
        <*> c .:? "bucketMetadata"
        <*> c .:? "starter"
        <*> c .:? "example"
        <*> c .: "expect"

-- | A file of @test/@, run from the package directory under cabal, or from
-- the repository root.
loadTestFile :: FilePath -> IO BS.ByteString
loadTestFile name = do
  fromPackage <- try (BS.readFile ("test/" <> name)) :: IO (Either IOException BS.ByteString)
  either (const (BS.readFile ("tramaj-libraries/test/" <> name))) pure fromPackage

loadCorpus :: IO Corpus
loadCorpus = do
  bytes <- loadTestFile "forwarder-corpus.json"
  either (fail . ("forwarder-corpus.json: " <>)) pure (eitherDecodeStrict bytes >>= parseEither parseCorpus)

-- | What one case gives, in the corpus's terms.
caseOutcome :: Corpus -> CorpusCase -> Value
caseOutcome corpus c = case sampleFor (ccSample c) of
  Nothing -> object ["error" .= ("no sample for " <> ccSample c)]
  Just sample -> outcome (evaluated (ccSource c) (forwarderContext info titleOf (withMetadata sample)))
  where
    (target, label) = cForwarder corpus
    info = ForwarderInfo {fiTarget = target, fiLabel = label, fiConsoleUrl = maybe (cConsoleUrl corpus) id (ccConsoleUrl c)}
    withMetadata s = case (ccBucketMetadata c, s) of
      (Just meta, Object o) -> Object (KeyMap.insert "bucket_metadata" meta o)
      _ -> s

corpusSpec :: Spec
corpusSpec = describe "the forwarder corpus" $ do
  corpus <- runIO loadCorpus

  it "names every case once" $
    let names = map ccName (cCases corpus) in nub names `shouldBe` names

  it "holds the starters and the worked example as this package defines them" $ do
    forM_ (cCases corpus) $ \c -> do
      forM_ (ccStarter c) $ \target -> (ccName c, Just (ccSource c)) `shouldBe` (ccName c, starterTemplate target)
      when (ccExample c == Just "worked-example") $ (ccName c, ccSource c) `shouldBe` (ccName c, forwarderWorkedExample)
    sort (nub (mapMaybe ccStarter (cCases corpus))) `shouldBe` sort (map fst starterTemplates)
    [() | c <- cCases corpus, ccExample c == Just "worked-example"] `shouldSatisfy` (not . null)

  it "covers every error code of the decoder" $ do
    let codes = [e | c <- cCases corpus, String e <- [field "error" (ccExpect c)]]
    forM_ ["not_a_value", "wrong_shape", "unknown_key", "wrong_type", "too_many_fields", "too_many_links", "no_text", "ParseError"] $ \code ->
      (code, code `elem` codes) `shouldBe` (code, True)

  forM_ (cCases corpus) $ \c -> it (T.unpack (ccName c)) $
    caseOutcome corpus c `shouldBe` ccExpect c

-- ─── Documents ───────────────────────────────────────────────────────────────

-- | The invoice page and Factur-X templates, held to
-- @test\/documents-corpus.json@: per case a context (what control-plane's
-- invoice context spec builds for its fixtures, which holds the two
-- equal) and the node each template gives, as JSON.
documentsCorpusSpec :: Spec
documentsCorpusSpec = describe "the documents corpus" $ do
  templates <- runIO (either (fail . T.unpack) pure Docs.loadDocumentTemplates)
  cases <- runIO $ do
    bytes <- loadTestFile "documents-corpus.json"
    either (fail . ("documents-corpus.json: " <>)) pure (eitherDecodeStrict bytes >>= parseEither parseDocumentCases)

  it "names every case once, and has at least an invoice, a credit note and a pro forma" $ do
    let names = map dcName cases
    nub names `shouldBe` names
    forM_ ["invoice-fr-standard-rate", "credit-note", "pro-forma", "receipt"] $ \n -> (n, n `elem` names) `shouldBe` (n, True)

  it "records the Factur-X node of every case but a receipt's (no type code)" $
    forM_ cases $ \c ->
      (dcName c, isJust (dcFacturX c)) `shouldBe` (dcName c, typeCodeOf (dcContext c) /= Just (String ""))

  forM_ cases $ \c -> describe (T.unpack (dcName c)) $ do
    it "lays out the page as recorded" $
      (Docs.documentJson (Docs.dtPage templates) (dcContext c)) `shouldBe'` dcPage c
    -- A receipt is the page alone: its case
    -- records no Factur-X node.
    forM_ (dcFacturX c) $ \x ->
      it "writes the Factur-X node as recorded" $
        (Docs.documentJson (Docs.dtFacturX templates) (dcContext c)) `shouldBe'` x
  where
    shouldBe' actual expected = case actual of
      Left e -> expectationFailure (T.unpack (Docs.renderTemplateFailure e))
      Right v -> v `shouldBe` expected

data DocumentCase = DocumentCase
  { dcName :: Text
  , dcContext :: Value
  , dcPage :: Value
  , dcFacturX :: Maybe Value
  }

parseDocumentCases :: Value -> Parser [DocumentCase]
parseDocumentCases = withObject "corpus" $ \o -> o .: "cases" >>= traverse parseCase
  where
    parseCase = withObject "case" $ \c -> DocumentCase <$> c .: "name" <*> c .: "context" <*> c .: "page" <*> c .:? "facturX"

typeCodeOf :: Value -> Maybe Value
typeCodeOf v = case v of
  Object o -> KeyMap.lookup "typeCode" o
  _ -> Nothing

-- | Every non-empty object of numbers in a value, at any depth.
numericMaps :: Value -> [KeyMap.KeyMap Value]
numericMaps = \case
  Object o ->
    [o | not (KeyMap.null o), all isNumber (KeyMap.elems o)] <> concatMap numericMaps (KeyMap.elems o)
  Array xs -> concatMap numericMaps (foldr (:) [] xs)
  _ -> []
  where
    isNumber (Number _) = True
    isNumber _ = False

{-# LANGUAGE TemplateHaskell #-}

-- | @samples\/forwarder-events.json@, embedded at compile time: one delivered
-- envelope per event of the notifier's default forwarder sets, then one per
-- event a forwarder sends only when it lists it: every other delivered event
-- of @docs\/events.md@ but @webhook.test@, so
-- that a template can be previewed and checked on each event a form offers.
--
-- 'embedFile' registers the file as a dependency of this module, so editing
-- it does rebuild this module (unlike @embedDir@, which does
-- not notice a changed file in its directory).
module TramajLibraries.Forwarder.Samples
  ( forwarderSamplesFile
  , forwarderSamples
  , sampleFor
    -- * A sample in the tenant's own dimensions
  , sampleDimensions
  , addDimension
  , fitSample
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Foldable (toList)
import Data.List (find, sortOn)
import Data.Text (Text)

-- | The file as it is in the repository, for a host that serves it
-- (control-plane's @GET \/lib\/forwarder-templates@).
forwarderSamplesFile :: ByteString
forwarderSamplesFile = $(makeRelativeToProject "samples/forwarder-events.json" >>= embedFile)

-- | Every sample as @(event name, envelope)@, in the file's order. Empty
-- only if the file is broken, which the unit suite catches.
forwarderSamples :: [(Text, Value)]
forwarderSamples = case eitherDecodeStrict forwarderSamplesFile of
  Right (Object o) | Just (Array xs) <- KeyMap.lookup "samples" o ->
    [(name, v) | v@(Object e) <- toList xs, Just (String name) <- [KeyMap.lookup "event" e]]
  _ -> []

-- | The sample envelope of one event, when there is one.
sampleFor :: Text -> Maybe Value
sampleFor ev = snd <$> find ((== ev) . fst) forwarderSamples

-- ─── A sample in the tenant's own dimensions ────────────────────────────────

-- | The dimension names the samples count in. A tenant counts in its own
-- (@min@, @gpu_min@, @eur_cents@...), so a template written for it reads
-- @$ctx.details.shortfall.min@ where the sample has only @tokens@.
-- The unit suite holds this list to the
-- file: every amounts map in it is keyed by these names.
sampleDimensions :: [Text]
sampleDimensions = ["tokens", "requests", "usd_cents", "credits", "seats"]

-- | An amounts map of the samples: not empty, every key one of
-- 'sampleDimensions' or of the names already added, every value a number.
-- @{"subtree_size": 3}@ is not one.
isAmounts :: [Text] -> KeyMap Value -> Bool
isAmounts added o =
  not (KeyMap.null o)
    && all ((`elem` (sampleDimensions <> added)) . Key.toText) (KeyMap.keys o)
    && all isNumber (KeyMap.elems o)
  where
    isNumber (Number _) = True
    isNumber _ = False

-- | The sample with the dimension @key@ added to every amounts map held
-- under a field named @field@ that lacks it (@added@: the names a fit
-- already added, which an amounts map may now hold too), at the amount of that map's
-- first dimension (in code-point order), so a whole amount stays whole.
-- 'Nothing' when no map changes. The field is matched by name wherever it
-- is, so a path read through a variable (@$g.cgConsumed.min@ inside a
-- @map@ over @grants@) is fitted too.
addDimension :: [Text] -> Text -> Text -> Value -> Maybe Value
addDimension added field key sample = case go sample of
  (v, True) -> Just v
  (_, False) -> Nothing
  where
    go (Object o) =
      let step k x =
            let (x1, below) = go x
                (x2, here) = if Key.toText k == field then grow x1 else (x1, False)
             in (x2, below || here)
          stepped = KeyMap.mapWithKey step o
       in (Object (fmap fst stepped), any snd stepped)
    go (Array xs) = let ys = fmap go xs in (Array (fmap fst ys), any snd ys)
    go v = (v, False)
    grow (Object m)
      | isAmounts added m
      , not (KeyMap.member (Key.fromText key) m)
      , ((_, amount) : _) <- sortOn fst (KeyMap.toList m) =
          (Object (KeyMap.insert (Key.fromText key) amount m), True)
    grow v = (v, False)

-- | A template run on a sample, the sample first given the dimensions the
-- template reads and it lacks: while the run fails on a missing path whose
-- last two names are an amounts map's field and a key it does not have
-- ('addDimension'), the key is added and the run is tried again, at most
-- eight times. The result is the sample as it was last run, the
-- dimensions added, in order, and the last run's outcome.
--
-- __Samples only.__ A live event or a delivery is never fitted: a template
-- that reads a dimension the event does not count fails there, as it
-- should. This is what lets a template written for the tenant's
-- dimensions be checked and previewed before the event it waits for has
-- happened. Every other failure, a wrong field above the amounts included,
-- is returned as it is.
fitSample :: (Value -> Either e a) -> (e -> Maybe [Text]) -> Value -> (Value, [Text], Either e a)
fitSample run missingPath = go (8 :: Int) []
  where
    go n added sample = case run sample of
      Left e
        | n > 0
        , Just path <- missingPath e
        , (key : field : _) <- reverse path
        , Just sample' <- addDimension added field key sample ->
            go (n - 1) (added <> [key]) sample'
      outcome -> (sample, added, outcome)

-- | Reserved bucket-metadata keys, as the notifier reads them from an event's
-- @bucket_metadata@. The notifier's copy of the one helper per component
-- that buckette keeps for metadata keys: @buckette\/<name>@ is what is written, and
-- @budgetz\/<name>@ is still read when the new key is absent, until
-- 2026-11-10. Nothing outside this module spells a prefix.
module Notifier.Metadata
  ( lookupReserved
  , bucketTitle
  , claimTitle
  ) where

import Data.Aeson (Value (Object, String))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T

-- | A reserved key by its bare name (@"bucket-title"@), new prefix first.
lookupReserved :: Text -> Value -> Maybe Value
lookupReserved name (Object o) =
  case KeyMap.lookup (Key.fromText ("buckette/" <> name)) o of
    Just v  -> Just v
    Nothing -> KeyMap.lookup (Key.fromText ("budgetz/" <> name)) o
lookupReserved _ _ = Nothing

-- | The name a human reads for a bucket, when its metadata sets one: a
-- non-blank string under @bucket-title@.
bucketTitle :: Value -> Maybe Text
bucketTitle meta = case lookupReserved "bucket-title" meta of
  Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
  _ -> Nothing

-- | The name a claim's (or claim reservation's) request gave itself in its
-- metadata: a non-blank string under @title@, the key the docs give, else
-- under @bucket-title@, which agents have sent too.
claimTitle :: Value -> Maybe Text
claimTitle meta = case lookupReserved "title" meta of
  Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
  _ -> bucketTitle meta

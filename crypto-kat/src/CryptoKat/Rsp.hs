-- | A reader for NIST CAVP response files (@.rsp@), the format the vectors
-- under @vectors/@ are kept in.
--
-- The format is line-oriented: @#@ starts a comment, @[Name = value]@ sets
-- a parameter for every record after it (until the same name is set
-- again), a blank line ends a record, @Name = value@ is a field of the
-- current record, and a bare word (GCM's @FAIL@) is a flag on it. Values
-- are kept as text; hex decoding is the caller's.
module CryptoKat.Rsp
  ( Record (..)
  , parseRsp
  , field
  , param
  , hasFlag
  , describe
  ) where

import Data.ByteString (ByteString)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

data Record = Record
  { recParams :: [(Text, Text)]
  -- ^ The bracketed parameters in force, in file order.
  , recFields :: [(Text, Text)]
  -- ^ @Name = value@ lines, in file order.
  , recFlags  :: [Text]
  -- ^ Bare words, such as @FAIL@.
  }
  deriving stock (Eq, Show)

parseRsp :: ByteString -> [Record]
parseRsp = go [] [] [] . map T.strip . T.lines . TE.decodeLatin1
  where
    go params fs flags [] = flush params fs flags []
    go params fs flags (l : ls)
      | T.null l = flush params fs flags (go params [] [] ls)
      | "#" `T.isPrefixOf` l = go params fs flags ls
      | "[" `T.isPrefixOf` l, "]" `T.isSuffixOf` l =
          let (k, v) = splitEq (T.drop 1 (T.dropEnd 1 l))
           in flush params fs flags (go (setParam k v params) [] [] ls)
      | T.any (== '=') l =
          let kv = splitEq l in go params (fs <> [kv]) flags ls
      | otherwise = go params fs (flags <> [l]) ls

    flush params fs flags rest
      | null fs && null flags = rest
      | otherwise = Record params fs flags : rest

    setParam k v ps = filter ((/= k) . fst) ps <> [(k, v)]

    splitEq t =
      let (k, v) = T.breakOn "=" t
       in (T.strip k, T.strip (T.drop 1 v))

-- | A field by name, compared case-insensitively (the files spell @Count@
-- and @COUNT@).
field :: Text -> Record -> Maybe Text
field name = fmap snd . find ((== T.toLower name) . T.toLower . fst) . recFields

param :: Text -> Record -> Maybe Text
param name = fmap snd . find ((== T.toLower name) . T.toLower . fst) . recParams

hasFlag :: Text -> Record -> Bool
hasFlag f = elem f . recFlags

-- | Where a record sits, for a failure message: its parameters and its
-- count (or test number), e.g. @[PTlen = 128, AADlen = 0] Count = 1@.
describe :: Record -> Text
describe r =
  let ps = [k <> " = " <> v | (k, v) <- recParams r, k `notElem` ["Keylen", "IVlen", "Taglen"]]
      ids = [k <> " = " <> v | (k, v) <- take 1 (recFields r)]
   in T.unwords (["[" <> T.intercalate ", " ps <> "]" | not (null ps)] <> ids)

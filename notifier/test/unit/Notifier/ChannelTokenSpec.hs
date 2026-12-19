-- | Channel tokens at rest (migration 007).
module Notifier.ChannelTokenSpec (spec) where

import Data.ByteString.Base16 qualified as Base16
import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as TE
import Notifier.Crypto (channelTokenMatches, hashChannelToken)
import Notifier.Types (ChannelToken (..))
import Test.Hspec

spec :: Spec
spec = describe "channel token hashing" $ do
  -- Migration 007 hashed the existing tokens in SQL with
  -- sha256(convert_to(token, 'UTF8')); a channel created before it keeps
  -- working only if the binary computes the same bytes. FIPS 180-2's "abc"
  -- vector is what both give.
  it "is SHA-256 of the UTF-8 text, the bytes migration 007 wrote" $
    Base16.encode (hashChannelToken (ChannelToken "abc"))
      `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  it "keeps 32 bytes, what the column's check asks" $
    BS.length (hashChannelToken (ChannelToken "2f6c1d7e-1b7a-4c7e-9d2a-0d7c5e3b9a10")) `shouldBe` 32
  it "accepts the token whose hash is stored" $ do
    let t = ChannelToken "2f6c1d7e-1b7a-4c7e-9d2a-0d7c5e3b9a10"
    channelTokenMatches (hashChannelToken t) t `shouldBe` True
  it "refuses another token, a prefix, a case change, and the stored hash itself" $ do
    let t = ChannelToken "2f6c1d7e-1b7a-4c7e-9d2a-0d7c5e3b9a10"
        stored = hashChannelToken t
    channelTokenMatches stored (ChannelToken "2f6c1d7e-1b7a-4c7e-9d2a-0d7c5e3b9a11") `shouldBe` False
    channelTokenMatches stored (ChannelToken "2f6c1d7e") `shouldBe` False
    channelTokenMatches stored (ChannelToken "2F6C1D7E-1B7A-4C7E-9D2A-0D7C5E3B9A10") `shouldBe` False
    channelTokenMatches stored (ChannelToken "") `shouldBe` False
    channelTokenMatches stored (ChannelToken (TE.decodeUtf8 (Base16.encode stored))) `shouldBe` False

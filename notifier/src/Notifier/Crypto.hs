-- | Secrets at rest and delivery signatures, for the notifier.
--
-- __Encryption__ is AES-256-GCM under @NOTIFIER_SECRETS_MASTER_KEY@, the
-- same construction as buckette's control plane uses (a fresh
-- 12-byte nonce per value, the 16-byte tag appended to the ciphertext, no
-- associated data) and the same key format (32 bytes, base64url, unpadded).
-- Copied rather than imported: the notifier depends on neither of the other
-- two packages.
--
-- __Signatures__ are what buckette-core's webhook signing puts on a
-- delivery: @sha256=@ followed by the lowercase hex HMAC-SHA256 of the raw
-- request body, keyed by the secret's UTF-8 bytes. 'verifySignature' is the
-- receiving half, and compares in constant time.
--
-- __Channel tokens__ are stored as their SHA-256
-- (migration 007): 'hashChannelToken' is what a new channel's row
-- keeps, 'channelTokenMatches' what a poll or a stream checks. A token is
-- 122 random bits the notifier minted, so a plain hash is enough.
module Notifier.Crypto
  ( encryptSecret
  , decryptSecret
  , parseMasterKey
  , generateMasterKeyText
  , verifySignature
  , signBody
  , hashChannelToken
  , channelTokenMatches
  ) where

import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types
  ( AEAD
  , AEADMode (AEAD_GCM)
  , AuthTag (..)
  , Cipher (cipherInit)
  , aeadInit
  , aeadSimpleDecrypt
  , aeadSimpleEncrypt
  )
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash.SHA256 qualified as SHA256
import Crypto.Random (getRandomBytes)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Base64.URL qualified as B64URL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Notifier.Types (ChannelToken (..))

-- | Encrypts with a fresh random nonce. Returns @(ciphertext <> tag, nonce)@.
encryptSecret :: ByteString -> ByteString -> IO (ByteString, ByteString)
encryptSecret masterKey plaintext = do
  nonce <- getRandomBytes 12
  aead  <- either (ioError . userError . T.unpack) pure (initGcm masterKey nonce)
  let (AuthTag tag, ct) = aeadSimpleEncrypt aead BS.empty plaintext 16
  pure (ct <> BA.convert tag, nonce)

-- | Inverse of 'encryptSecret'. 'Left' on a wrong master key or a tampered
-- value; the message says which step failed and nothing about the value.
decryptSecret :: ByteString -> ByteString -> ByteString -> Either Text ByteString
decryptSecret masterKey nonce ctAndTag
  | BS.length ctAndTag < 16 = Left "secret decryption failed (stored value too short)"
  | otherwise = do
      aead <- initGcm masterKey nonce
      let (ct, tagBytes) = BS.splitAt (BS.length ctAndTag - 16) ctAndTag
          tag = AuthTag (BA.convert tagBytes)
      maybe (Left "secret decryption failed (tampered or wrong master key)") Right
        (aeadSimpleDecrypt aead BS.empty ct tag :: Maybe ByteString)

-- | Reads @NOTIFIER_SECRETS_MASTER_KEY@: base64url, padded or not, decoding
-- to exactly 32 bytes.
parseMasterKey :: Text -> Either String ByteString
parseMasterKey txt =
  case B64URL.decodeUnpadded raw <> B64URL.decodePadded raw of
    Right bs | BS.length bs == 32 -> Right bs
    Right _  -> Left "NOTIFIER_SECRETS_MASTER_KEY must decode to exactly 32 bytes"
    Left _   -> Left "NOTIFIER_SECRETS_MASTER_KEY is not base64url"
  where
    raw = TE.encodeUtf8 (T.strip txt)

-- | A fresh master key in the format 'parseMasterKey' reads; printed by
-- @notifier gen-secret master-key@.
generateMasterKeyText :: IO Text
generateMasterKeyText = do
  bs <- getRandomBytes 32
  pure (TE.decodeUtf8Lenient (B64URL.encodeUnpadded (bs :: ByteString)))

-- | The header value buckette-core sends for this body under this secret.
-- Used by the tests; the notifier itself never signs anything.
signBody :: ByteString -> ByteString -> ByteString
signBody secret body = "sha256=" <> Base16.encode (SHA256.hmac secret body)

-- | Whether a signature header value is the HMAC-SHA256 of the body under
-- the secret. Accepts the @sha256=@ prefix (what core sends) and hex in
-- either case; anything else, including a missing prefix, is a mismatch.
-- The digest comparison is constant-time.
verifySignature :: ByteString -> ByteString -> ByteString -> Bool
verifySignature secret body header =
  case BS.stripPrefix "sha256=" header of
    Nothing  -> False
    Just hex -> case Base16.decode (lowerHex hex) of
      Right given -> BA.constEq given (SHA256.hmac secret body)
      Left _      -> False
  where
    lowerHex = BS.map (\w -> if w >= 65 && w <= 70 then w + 32 else w)

initGcm :: ByteString -> ByteString -> Either Text (AEAD AES256)
initGcm masterKey nonce = do
  cipher <- cryptoFailableToEither "invalid master key" (cipherInit masterKey)
  cryptoFailableToEither "invalid nonce" (aeadInit AEAD_GCM cipher nonce)

cryptoFailableToEither :: Text -> CryptoFailable a -> Either Text a
cryptoFailableToEither ctx (CryptoFailed e) = Left (ctx <> ": " <> T.pack (show e))
cryptoFailableToEither _   (CryptoPassed a) = Right a

-- | SHA-256 of the token's UTF-8 text: the 32 bytes @channels.token_hash@
-- holds. Migration 007 computed the same bytes in SQL
-- (@sha256(convert_to(token, 'UTF8'))@) for the channels that existed
-- before it, so the two must stay the same function.
hashChannelToken :: ChannelToken -> ByteString
hashChannelToken (ChannelToken t) = SHA256.hash (TE.encodeUtf8 t)

-- | Whether a presented token is the one whose hash is stored. The
-- comparison of the two digests is constant-time.
channelTokenMatches :: ByteString -> ChannelToken -> Bool
channelTokenMatches stored presented = BA.constEq stored (hashChannelToken presented)

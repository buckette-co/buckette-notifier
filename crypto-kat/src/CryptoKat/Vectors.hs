{-# LANGUAGE TemplateHaskell #-}

-- | The vector files, embedded at compile time so that a binary carries
-- them (the boot self-test runs where no checkout exists).
--
-- 'embedFile' registers each file as a dependency of this module, so
-- editing a vector does rebuild it (unlike @embedDir@, which
-- does not notice a changed file in its directory). A file added to @vectors/@ is read only once it is
-- named here.
module CryptoKat.Vectors
  ( gcmEncrypt256
  , gcmDecrypt256
  , sha256Short
  , sha256Long
  , sha256Monte
  , hmac
  , ed25519
  , x25519
  , ecdhP256
  ) where

import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)

-- | @mac/gcmtestvectors.zip@, @gcmEncryptExtIV256.rsp@ (subset).
gcmEncrypt256 :: ByteString
gcmEncrypt256 = $(makeRelativeToProject "vectors/gcmEncryptExtIV256.rsp" >>= embedFile)

-- | @mac/gcmtestvectors.zip@, @gcmDecrypt256.rsp@ (subset).
gcmDecrypt256 :: ByteString
gcmDecrypt256 = $(makeRelativeToProject "vectors/gcmDecrypt256.rsp" >>= embedFile)

-- | @shs/shabytetestvectors.zip@, @SHA256ShortMsg.rsp@ (subset).
sha256Short :: ByteString
sha256Short = $(makeRelativeToProject "vectors/SHA256ShortMsg.rsp" >>= embedFile)

-- | @shs/shabytetestvectors.zip@, @SHA256LongMsg.rsp@ (subset).
sha256Long :: ByteString
sha256Long = $(makeRelativeToProject "vectors/SHA256LongMsg.rsp" >>= embedFile)

-- | @shs/shabytetestvectors.zip@, @SHA256Monte.rsp@ (whole).
sha256Monte :: ByteString
sha256Monte = $(makeRelativeToProject "vectors/SHA256Monte.rsp" >>= embedFile)

-- | @mac/hmactestvectors.zip@, @HMAC.rsp@ (subset, @L=32@).
hmac :: ByteString
hmac = $(makeRelativeToProject "vectors/HMAC.rsp" >>= embedFile)

-- | RFC 8032, section 7.1, TEST 1 to 3.
ed25519 :: ByteString
ed25519 = $(makeRelativeToProject "vectors/ed25519-rfc8032.txt" >>= embedFile)

-- | RFC 7748, sections 5.2 and 6.1.
x25519 :: ByteString
x25519 = $(makeRelativeToProject "vectors/x25519-rfc7748.txt" >>= embedFile)

-- | @components/ecccdhtestvectors.zip@, @KAS_ECC_CDH_PrimitiveTest.txt@
-- (the @[P-256]@ section).
ecdhP256 :: ByteString
ecdhP256 = $(makeRelativeToProject "vectors/ecccdh-P256.rsp" >>= embedFile)

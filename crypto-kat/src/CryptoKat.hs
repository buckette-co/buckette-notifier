-- | Known-answer tests for every primitive budgetz-core, control-plane and
-- the notifier compute with:
--
-- * SHA-256 — @Crypto.Hash.SHA256.hash@ (cryptohash-sha256): API-key,
--   session-token and content hashes.
-- * HMAC-SHA256 — @Crypto.Hash.SHA256.hmac@ (cryptohash-sha256): webhook
--   and callback signatures, the unreachable-mail signature.
-- * AES-256-GCM — crypton's @aeadSimpleEncrypt@ / @aeadSimpleDecrypt@ with a
--   96-bit nonce and a 128-bit tag: secrets at rest in all three services.
-- * Ed25519 — crypton's @Crypto.PubKey.Ed25519@: proof and commit tokens.
-- * X25519 and P-256 ECDH — crypton's @Crypto.ECC@ (@decodeScalar@,
--   @decodePoint@, @ecdh@, @scalarToPoint@), the calls the @tls@ client
--   makes for the key exchange of every outbound HTTPS request (webhooks,
--   mail, payment and GitHub APIs, budgetz-core from control-plane). These
--   are the two groups it offers first after the hybrid ones; the hybrid
--   X25519MLKEM768 is this X25519 plus @mlkem@, which is not covered.
--
-- Each check calls the library exactly the way the services do (same
-- functions, same nonce and tag lengths), so a pass says those calls give
-- the published answers on the machine that ran them. That is what a
-- booted port cannot say: a crypto library once booted cleanly and then
-- died with SIGILL on its first real request.
--
-- 'results' is pure and cheap (well under a second: the costliest part is
-- the SHA-256 Monte Carlo test, 100 000 hashes), so it can run in a unit
-- suite, at boot, or from a @selftest@ subcommand alike. Random generation
-- (@Crypto.Random@) has no known answer and is not covered.
--
-- This is not a FIPS 140 claim: crypton and cryptohash-sha256 are not
-- validated modules.
module CryptoKat
  ( Algorithm (..)
  , algorithmName
  , Failure (..)
  , renderFailure
  , Result (..)
  , results
  , failures
  , VectorFile (..)
  , Kind (..)
  , vectorFiles
  , checkFile
  , checkFiles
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
import Crypto.ECC
  ( Curve_P256R1
  , Curve_X25519
  , EllipticCurve (decodePoint, decodeScalar, encodePoint, scalarToPoint)
  , EllipticCurveDH (ecdh)
  , SharedSecret (..)
  )
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash.SHA256 qualified as SHA256
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.Bits (xor)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Maybe (isJust, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Text.Read (readMaybe)

import CryptoKat.Rsp
import CryptoKat.Vectors qualified as V

data Algorithm = Sha256 | HmacSha256 | Aes256Gcm | Ed25519 | X25519 | P256Ecdh
  deriving stock (Eq, Ord, Show, Enum, Bounded)

algorithmName :: Algorithm -> Text
algorithmName = \case
  Sha256     -> "SHA-256"
  HmacSha256 -> "HMAC-SHA256"
  Aes256Gcm  -> "AES-256-GCM"
  Ed25519    -> "Ed25519"
  X25519     -> "X25519"
  P256Ecdh   -> "P-256 ECDH"

-- | How to read a file's records.
data Kind
  = ShaMsg      -- ^ @SHA256ShortMsg.rsp@ / @SHA256LongMsg.rsp@: Len, Msg, MD.
  | ShaMonte    -- ^ @SHA256Monte.rsp@: Seed, then COUNT / MD checkpoints.
  | Hmac        -- ^ @HMAC.rsp@: Klen, Tlen, Key, Msg, Mac.
  | GcmEncrypt  -- ^ @gcmEncryptExt*.rsp@: Key, IV, PT, AAD, CT, Tag.
  | GcmDecrypt  -- ^ @gcmDecrypt*.rsp@: as above, or FAIL for a forged tag.
  | Ed25519Rfc  -- ^ RFC 8032 section 7.1: SK, PK, Msg, Sig.
  | X25519Rfc   -- ^ RFC 7748 sections 5.2 and 6.1: Scalar, U, Out, and
                --   Iterations for the iterated test.
  | EcdhCavp    -- ^ @KAS_ECC_CDH_PrimitiveTest.txt@: QCAVSx, QCAVSy, dIUT,
                --   QIUTx, QIUTy, ZIUT.
  deriving stock (Eq, Show)

kindAlgorithm :: Kind -> Algorithm
kindAlgorithm = \case
  ShaMsg     -> Sha256
  ShaMonte   -> Sha256
  Hmac       -> HmacSha256
  GcmEncrypt -> Aes256Gcm
  GcmDecrypt -> Aes256Gcm
  Ed25519Rfc -> Ed25519
  X25519Rfc  -> X25519
  EcdhCavp   -> P256Ecdh

data VectorFile = VectorFile
  { vfName     :: Text
  -- ^ The published file it was cut from, for messages.
  , vfKind     :: Kind
  , vfContents :: ByteString
  }

-- | The embedded vectors (see @crypto-kat/vectors/README.md@).
vectorFiles :: [VectorFile]
vectorFiles =
  [ VectorFile "SHA256ShortMsg.rsp" ShaMsg V.sha256Short
  , VectorFile "SHA256LongMsg.rsp" ShaMsg V.sha256Long
  , VectorFile "SHA256Monte.rsp" ShaMonte V.sha256Monte
  , VectorFile "HMAC.rsp" Hmac V.hmac
  , VectorFile "gcmEncryptExtIV256.rsp" GcmEncrypt V.gcmEncrypt256
  , VectorFile "gcmDecrypt256.rsp" GcmDecrypt V.gcmDecrypt256
  , VectorFile "RFC 8032 section 7.1" Ed25519Rfc V.ed25519
  , VectorFile "RFC 7748 sections 5.2 and 6.1" X25519Rfc V.x25519
  , VectorFile "KAS_ECC_CDH_PrimitiveTest.txt" EcdhCavp V.ecdhP256
  ]

data Failure = Failure
  { failAlgorithm :: Algorithm
  , failSource    :: Text
  -- ^ The vector file.
  , failCase      :: Text
  -- ^ Which record, e.g. @[PTlen = 128, AADlen = 0] Count = 1@.
  , failReason    :: Text
  }
  deriving stock (Eq, Show)

renderFailure :: Failure -> Text
renderFailure f =
  algorithmName (failAlgorithm f) <> ": " <> failSource f <> " " <> failCase f
    <> ": " <> failReason f

-- | One line of a self-test report: how many vectors ran for an algorithm
-- and which of them failed.
data Result = Result
  { resAlgorithm :: Algorithm
  , resCases     :: Int
  , resFailures  :: [Failure]
  }
  deriving stock (Eq, Show)

-- | Every algorithm, checked against the embedded vectors, in 'Algorithm'
-- order.
results :: [Result]
results = checkFiles vectorFiles

failures :: [Failure]
failures = concatMap resFailures results

-- | Check the given files and group the outcome per algorithm. An
-- algorithm with no file is absent; a file that yields no vector at all
-- is a failure (an empty or unreadable embed must not pass).
checkFiles :: [VectorFile] -> [Result]
checkFiles files =
  [ Result alg (sum (map fst checked)) (concatMap snd checked)
  | alg <- [minBound .. maxBound]
  , let checked = [checkFile vf | vf <- files, kindAlgorithm (vfKind vf) == alg]
  , not (null checked)
  ]

-- | Number of vectors checked in one file, and the failures.
checkFile :: VectorFile -> (Int, [Failure])
checkFile vf =
  let recs = parseRsp (vfContents vf)
      (n, fs) = case vfKind vf of
        ShaMsg     -> perRecord (field "MD") checkShaMsg recs
        ShaMonte   -> checkMonte recs
        Hmac       -> perRecord (field "Mac") checkHmac recs
        GcmEncrypt -> perRecord (field "Tag") checkGcmEncrypt recs
        GcmDecrypt -> perRecord (field "Tag") checkGcmDecrypt recs
        Ed25519Rfc -> perRecord (field "Sig") checkEd25519 recs
        X25519Rfc  -> perRecord (field "Out") checkX25519 recs
        EcdhCavp   -> perRecord (field "ZIUT") checkEcdhP256 recs
      mk (c, why) = Failure (kindAlgorithm (vfKind vf)) (vfName vf) c why
      empty = [mk ("", "no vectors read from the file") | n == 0]
   in (n, map mk fs <> empty)

-- | Run a per-record check over the records that are vectors (those with
-- the given answer field; the others are headers such as a seed).
perRecord
  :: (Record -> Maybe Text)
  -> (Record -> Either Text ())
  -> [Record]
  -> (Int, [(Text, Text)])
perRecord isVector check recs =
  let vectors = filter (isJust . isVector) recs
   in ( length vectors
      , [ (describe r, why) | r <- vectors, Left why <- [check r] ]
      )

-- * Inputs

hexField :: Text -> Record -> Either Text ByteString
hexField name r = case field name r of
  Nothing -> Left ("missing field " <> name)
  Just t  -> either (const (Left ("bad hex in " <> name))) Right
               (Base16.decode (TE.encodeUtf8 t))

intField :: Text -> Record -> Either Text Int
intField name r = case field name r >>= readMaybe . T.unpack of
  Nothing -> Left ("missing or bad number in " <> name)
  Just n  -> Right n

intParam :: Text -> Record -> Either Text Int
intParam name r = case param name r >>= readMaybe . T.unpack of
  Nothing -> Left ("missing or bad parameter " <> name)
  Just n  -> Right n

expect :: Text -> ByteString -> ByteString -> Either Text ()
expect what want got
  | want == got = Right ()
  | otherwise =
      Left (what <> ": expected " <> hex want <> ", got " <> hex got)
  where
    hex = TE.decodeLatin1 . Base16.encode

-- * SHA-256

checkShaMsg :: Record -> Either Text ()
checkShaMsg r = do
  bits <- intField "Len" r
  msg  <- BS.take (bits `div` 8) <$> hexField "Msg" r
  md   <- hexField "MD" r
  expect "digest" md (SHA256.hash msg)

-- | SHAVS's Monte Carlo test: from the seed, each checkpoint is 1000
-- chained hashes of the last three digests; a checkpoint seeds the next.
-- The first mismatch ends the run, since every later checkpoint depends
-- on it.
checkMonte :: [Record] -> (Int, [(Text, Text)])
checkMonte recs =
  case mapMaybe (\r -> (,) r <$> field "Seed" r) recs of
    [(seedRec, _)] -> case hexField "Seed" seedRec of
      Left why  -> (0, [("Seed", why)])
      Right seed ->
        let checkpoints = filter (isJust . field "MD") recs
         in (length checkpoints, walk seed checkpoints)
    _ -> (0, [("Seed", "expected exactly one seed")])
  where
    walk _ [] = []
    walk seed (r : rest) =
      let md = monteStep seed
       in case hexField "MD" r >>= \want -> expect "checkpoint" want md of
            Left why -> [(describe r, why)]
            Right () -> walk md rest

    monteStep seed =
      let step (a, b, c) _ = (b, c, SHA256.hash (a <> b <> c))
          (_, _, md) = foldl' step (seed, seed, seed) [1 .. 1000 :: Int]
       in md

-- * HMAC-SHA256

checkHmac :: Record -> Either Text ()
checkHmac r = do
  tlen <- intField "Tlen" r
  key  <- hexField "Key" r
  msg  <- hexField "Msg" r
  mac  <- hexField "Mac" r
  expect "mac" mac (BS.take tlen (SHA256.hmac key msg))

-- * AES-256-GCM

initGcm :: ByteString -> ByteString -> Either Text (AEAD AES256)
initGcm key iv = do
  cipher <- failable "key" (cipherInit key)
  failable "iv" (aeadInit AEAD_GCM cipher iv)
  where
    failable what = \case
      CryptoPassed a -> Right a
      CryptoFailed e -> Left (what <> " refused: " <> T.pack (show e))

checkGcmEncrypt :: Record -> Either Text ()
checkGcmEncrypt r = do
  tagBits <- intParam "Taglen" r
  key <- hexField "Key" r
  iv  <- hexField "IV" r
  pt  <- hexField "PT" r
  aad <- hexField "AAD" r
  ct  <- hexField "CT" r
  tag <- hexField "Tag" r
  aead <- initGcm key iv
  let (AuthTag got, gotCt) = aeadSimpleEncrypt aead aad pt (tagBits `div` 8)
  expect "ciphertext" ct gotCt
  expect "tag" tag (BA.convert got)

checkGcmDecrypt :: Record -> Either Text ()
checkGcmDecrypt r = do
  key <- hexField "Key" r
  iv  <- hexField "IV" r
  ct  <- hexField "CT" r
  aad <- hexField "AAD" r
  tag <- hexField "Tag" r
  aead <- initGcm key iv
  let got = aeadSimpleDecrypt aead aad ct (AuthTag (BA.convert tag)) :: Maybe ByteString
  if hasFlag "FAIL" r
    then maybe (Right ()) (const (Left "accepted a forged tag")) got
    else do
      pt <- hexField "PT" r
      maybe (Left "refused an authentic tag") (expect "plaintext" pt) got

-- * Ed25519

checkEd25519 :: Record -> Either Text ()
checkEd25519 r = do
  skBytes  <- hexField "SK" r
  pkBytes  <- hexField "PK" r
  msg      <- hexField "Msg" r
  sigBytes <- hexField "Sig" r
  sk  <- failable "secret key" (Ed25519.secretKey skBytes)
  pk  <- failable "public key" (Ed25519.publicKey pkBytes)
  sig <- failable "signature" (Ed25519.signature sigBytes)
  let derived = Ed25519.toPublic sk
  expect "public key" pkBytes (BA.convert derived)
  expect "signature" sigBytes (BA.convert (Ed25519.sign sk derived msg))
  if not (Ed25519.verify pk msg sig)
    then Left "refused an authentic signature"
    else if Ed25519.verify pk (flipFirstBit msg) sig
      then Left "accepted a signature over a different message"
      else Right ()
  where
    failable what = \case
      CryptoPassed a -> Right a
      CryptoFailed e -> Left (what <> " refused: " <> T.pack (show e))
    flipFirstBit m = case BS.uncons m of
      Nothing      -> BS.singleton 0
      Just (b, bs) -> BS.cons (b `xor` 1) bs

-- * Key exchange: X25519 and P-256 ECDH

x25519 :: Proxy Curve_X25519
x25519 = Proxy

p256 :: Proxy Curve_P256R1
p256 = Proxy

-- | 'CryptoFailable' to a message, for the curve calls.
refused :: Text -> CryptoFailable a -> Either Text a
refused what = \case
  CryptoPassed a -> Right a
  CryptoFailed e -> Left (what <> " refused: " <> T.pack (show e))

-- | X25519(Scalar, U) through 'ecdh', the call @tls@'s @groupDecapsulate@
-- and @deriveEncrypt@ make, or the RFC's iterated function. When U is the
-- base point, also the public key 'scalarToPoint' derives (what
-- @curveGenerateKeyPair@ sends).
checkX25519 :: Record -> Either Text ()
checkX25519 r = do
  scalar <- hexField "Scalar" r
  u      <- hexField "U" r
  out    <- hexField "Out" r
  n <- case field "Iterations" r of
    Nothing -> Right 1
    Just _  -> intField "Iterations" r
  got <- iterateDh n scalar u
  expect "output" out got
  if u == basePoint && n == 1
    then do
      s <- refused "scalar" (decodeScalar x25519 scalar)
      expect "public key" out (encodePoint x25519 (scalarToPoint x25519 s))
    else Right ()
  where
    basePoint = BS.cons 9 (BS.replicate 31 0)
    iterateDh :: Int -> ByteString -> ByteString -> Either Text ByteString
    iterateDh n k u
      | n <= 0 = Right k
      | otherwise = do
          s <- refused "scalar" (decodeScalar x25519 k)
          p <- refused "u-coordinate" (decodePoint x25519 u)
          SharedSecret z <- refused "exchange" (ecdh x25519 s p)
          iterateDh (n - 1) (BA.convert z) k

-- | P-256 ECDH as @tls@ runs it: the peer's point decoded from its
-- uncompressed encoding (@04 || x || y@), 'ecdh' with our scalar, and our
-- public point derived from the scalar.
checkEcdhP256 :: Record -> Either Text ()
checkEcdhP256 r = do
  qx <- hexField "QCAVSx" r
  qy <- hexField "QCAVSy" r
  d  <- hexField "dIUT" r
  ox <- hexField "QIUTx" r
  oy <- hexField "QIUTy" r
  z  <- hexField "ZIUT" r
  s <- refused "scalar" (decodeScalar p256 d)
  peer <- refused "peer point" (decodePoint p256 (BS.cons 4 (qx <> qy)))
  expect "public point" (BS.cons 4 (ox <> oy))
    (encodePoint p256 (scalarToPoint p256 s))
  SharedSecret got <- refused "exchange" (ecdh p256 s peer)
  expect "shared secret" z (BA.convert got)

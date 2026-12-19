# Known-answer vectors

Subsets of published test vectors, read by `CryptoKat` (embedded at build
time). Each `.rsp` file keeps NIST's own header and copies its records
verbatim; the comment block under the header says which archive it comes
from and how the subset was chosen. Kept small on purpose (about 87 KB in
all): the selection follows what the services actually call, not the
whole matrix.

| File | Source | Subset |
|---|---|---|
| `SHA256ShortMsg.rsp` | CAVP `shs/shabytetestvectors.zip` | Len 0, 8, 16, 24, 32 and the one-block padding edges 432–512 |
| `SHA256LongMsg.rsp` | same | first two records |
| `SHA256Monte.rsp` | same | whole file (seed, 100 checkpoints) |
| `HMAC.rsp` | CAVP `mac/hmactestvectors.zip` | `L=32`, `Tlen = 32`, two records per key length (40, 45, 64, 70, 74 bytes) |
| `gcmEncryptExtIV256.rsp` | CAVP `mac/gcmtestvectors.zip` | 96-bit IV, 128-bit tag, Count 0–1 of every PT × AAD length |
| `gcmDecrypt256.rsp` | same | 96-bit IV, 128-bit tag, Count 0–3 of every PT × AAD length (authentic and `FAIL`) |
| `ed25519-rfc8032.txt` | RFC 8032, section 7.1 | TEST 1, 2, 3 (CAVP has no `.rsp` file for EdDSA) |
| `x25519-rfc7748.txt` | RFC 7748, sections 5.2 and 6.1 | both scalar multiplications, the iterated test at 1 and 1,000 iterations (not 1,000,000), the Alice/Bob exchange as four multiplications (CAVP has no file for X25519) |
| `ecccdh-P256.rsp` | CAVP `components/ecccdhtestvectors.zip`, `KAS_ECC_CDH_PrimitiveTest.txt` | the whole `[P-256]` section, COUNT 0–24 |

The last two are the `tls` client's key exchange: X25519 and P-256 are the groups `tls` offers after its hybrid
ones, run through crypton's `Crypto.ECC` as `tls` calls it. The hybrid
X25519MLKEM768, which `tls` offers first in TLS 1.3, is this X25519 plus the
`mlkem` package, and its ML-KEM half is not covered; nor are certificate
signatures (RSA, ECDSA), AES-128-GCM or ChaCha20-Poly1305.

CAVP archives are under
`https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/`.
The archives these were cut from (fetched 2026-10-21) had SHA-256
`929ef80b…f4c9b8` (shabytetestvectors.zip), `418c3837…7ae4bd`
(hmactestvectors.zip) and `f9fc479e…f26a023` (gcmtestvectors.zip);
`ecccdhtestvectors.zip`, fetched 2026-11-21, had `5fff0925…05b0ea39`.

To add a primitive: cut its vectors here, name the file in
`CryptoKat.Vectors`, and give it a `Kind` and a check in `CryptoKat`
that calls the library the way the service does.

These are known-answer tests, not a FIPS 140 claim: crypton and
cryptohash-sha256 are not validated modules.

-- Channel tokens are stored hashed. A token used
-- to sit here in the clear, so the nightly dump held a credential that opens
-- every channel's feed; now the row keeps SHA-256 of the token's UTF-8 text,
-- and Notifier.Crypto.channelTokenMatches hashes the token a poll or a stream presents
-- before comparing, in constant time.
--
-- No salt or slow hash: a token is a UUIDv4 the notifier minted (122 random
-- bits), not something a person chose. The notifier never shows a token
-- again after the create response, so nothing needs the plaintext; the
-- copies that are re-used (control-plane's encrypted one, the Console's in
-- browser storage, the CLI's) are elsewhere and unchanged.
--
-- Existing channels keep their tokens: each is hashed in place with
-- PostgreSQL's built-in sha256 (11+, no extension), the same bytes as
-- Crypto.Hash.SHA256.hash . encodeUtf8 in the binary. One transaction, so
-- a failure leaves the plaintext column as it was. Once applied, a notifier
-- binary from before this migration cannot read the table (its column is
-- gone): it answers 500 until it is replaced, and rolling the image back
-- past this migration means restoring the database from before it.

BEGIN;

ALTER TABLE channels ADD COLUMN token_hash BYTEA;

UPDATE channels SET token_hash = sha256(convert_to(token, 'UTF8'));

ALTER TABLE channels
    ALTER COLUMN token_hash SET NOT NULL,
    ADD CONSTRAINT channels_token_hash_is_sha256
        CHECK (octet_length(token_hash) = 32),
    DROP COLUMN token;

COMMIT;

-- A channel's signing secret (forwarders need signed deliveries, so that
-- nobody can spoof one). When set, a delivery to the channel must carry a valid
-- X-Buckette-Signature (HMAC-SHA256 of the raw body under this secret) or
-- it is refused with a 401 before anything is queued.
--
-- Stored AES-256-GCM under NOTIFIER_SECRETS_MASTER_KEY (Notifier.Crypto):
-- secret_enc is the ciphertext followed by the 16-byte tag, secret_nonce
-- the 12-byte nonce, the layout buckette's control plane uses for its own secrets.
-- Both null means "no secret": every channel created before this migration,
-- and every one created without a secret since. Those keep accepting an
-- unsigned delivery exactly as before.

ALTER TABLE channels
    ADD COLUMN secret_enc   BYTEA,
    ADD COLUMN secret_nonce BYTEA,
    ADD CONSTRAINT channels_secret_both_or_neither
        CHECK ((secret_enc IS NULL) = (secret_nonce IS NULL));

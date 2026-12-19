-- The per-bucket throttle on repeated refusals
-- (Notifier.Forward.Throttle): one row per forwarder, bucket and event that
-- the throttle has seen. Ingress locks the row in the delivery's
-- transaction, decides whether to queue the message or only count it, and
-- writes the state back.
--
-- sent: messages posted since the sequence last started; the gap before the
-- next one is 2^sent minutes, at most 60. held / held_since: events held
-- back since the last message posted, reported in the next one. A row is
-- inserted empty (last_sent_at null) just before its first decision so that
-- concurrent deliveries for one key serialise on it. The forward worker
-- deletes rows not touched for a day.
--
-- Additive: a notifier binary from before this migration neither reads nor
-- writes the table, so rolling the image back needs nothing (it just posts
-- every refusal again).

CREATE TABLE forward_throttle (
    forwarder_id UUID        NOT NULL REFERENCES forwarders(id) ON DELETE CASCADE,
    bucket_id    TEXT        NOT NULL,
    event        TEXT        NOT NULL,
    sent         INTEGER     NOT NULL DEFAULT 0,
    last_sent_at TIMESTAMPTZ,
    last_seen_at TIMESTAMPTZ,
    held         INTEGER     NOT NULL DEFAULT 0,
    held_since   TIMESTAMPTZ,
    created_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (forwarder_id, bucket_id, event)
);

CREATE INDEX idx_forward_throttle_last_seen ON forward_throttle (coalesce(last_seen_at, created_at));

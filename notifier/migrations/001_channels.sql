-- notifier: initial schema. Entirely separate database from budgetz-core's
-- and control-plane's own — three services, three schemas, never applied
-- cross-database.

CREATE TABLE channels (
    id         UUID        PRIMARY KEY,
    token      TEXT        NOT NULL,
    kind       TEXT        NOT NULL DEFAULT 'none',
    metadata   JSONB,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Undelivered events queued per channel, drained by long-poll (see
-- Notifier.DB.Queries.dequeueEvent: SELECT ... FOR UPDATE SKIP LOCKED,
-- then DELETE the row it locked -- same row-level-serialization idiom
-- budgetz-core's own scheduler sweeps use).
CREATE TABLE channel_events (
    id         UUID        PRIMARY KEY DEFAULT gen_random_uuid(),
    channel_id UUID        NOT NULL REFERENCES channels(id) ON DELETE CASCADE,
    payload    JSONB       NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_channel_events_channel_id_created_at
    ON channel_events(channel_id, created_at);

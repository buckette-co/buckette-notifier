-- Forwarders and their outbox.
--
-- A forwarder belongs to one signed channel and sends each matching event it
-- receives to one third-party target (Slack only, for now). Its credential
-- (for Slack, the incoming-webhook URL, which is itself the credential) is
-- stored AES-256-GCM under NOTIFIER_SECRETS_MASTER_KEY, the layout
-- channels.secret_enc / secret_nonce use (migration 003), and is never
-- returned by any route: secret_hint is what is shown.
--
-- events: the event names it sends; empty means the target's default set
-- (Notifier.Forward.Buckette.defaultEvents).
--
-- consecutive_failures counts permanent refusals (a 4xx other than 429) in a
-- row; the third disables the forwarder and disabled_reason says why.
-- paused_until is set from a 429's Retry-After and holds every row of the
-- forwarder, queued or yet to come, until then.

CREATE TABLE forwarders (
    id                   UUID        PRIMARY KEY DEFAULT gen_random_uuid(),
    channel_id           UUID        NOT NULL REFERENCES channels(id) ON DELETE CASCADE,
    target               TEXT        NOT NULL CHECK (target IN ('slack')),
    label                TEXT        NOT NULL,
    events               TEXT[]      NOT NULL DEFAULT '{}',
    secret_enc           BYTEA       NOT NULL,
    secret_nonce         BYTEA       NOT NULL,
    secret_hint          TEXT        NOT NULL,
    enabled              BOOLEAN     NOT NULL DEFAULT true,
    disabled_reason      TEXT,
    consecutive_failures INTEGER     NOT NULL DEFAULT 0,
    paused_until         TIMESTAMPTZ,
    created_at           TIMESTAMPTZ NOT NULL DEFAULT now(),
    last_ok_at           TIMESTAMPTZ,
    last_error_at        TIMESTAMPTZ,
    last_error           TEXT
);

CREATE INDEX idx_forwarders_channel_id ON forwarders(channel_id);

-- One row per message still to send. body is the rendered request body (the
-- bytes the target receives), not the incoming event; it carries no
-- credential, which is added at send time from the forwarder. A row is
-- claimed by writing leased_until in the selecting statement,
-- and deleted once sent, refused for
-- good, or out of attempts.
CREATE TABLE forward_outbox (
    id              UUID        PRIMARY KEY DEFAULT gen_random_uuid(),
    forwarder_id    UUID        NOT NULL REFERENCES forwarders(id) ON DELETE CASCADE,
    event           TEXT        NOT NULL,
    body            JSONB       NOT NULL,
    dedup_key       TEXT,
    attempts        INTEGER     NOT NULL DEFAULT 0,
    next_attempt_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    leased_until    TIMESTAMPTZ,
    created_at      TIMESTAMPTZ NOT NULL DEFAULT clock_timestamp()
);

CREATE INDEX idx_forward_outbox_due ON forward_outbox(next_attempt_at);
CREATE INDEX idx_forward_outbox_forwarder ON forward_outbox(forwarder_id, created_at);

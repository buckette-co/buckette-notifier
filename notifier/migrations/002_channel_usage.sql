-- Backlog (ep): notifier fleet garbage collection, observability half.
-- Monotonic last-use timestamps on a channel -- last incoming delivery,
-- last successful drain (poll or SSE). No concurrency control needed:
-- writers only ever set "now", so a clock reset going backwards is the
-- only hazard, guarded application-side (see Notifier.DB.Queries).

ALTER TABLE channels
    ADD COLUMN last_notified_at TIMESTAMPTZ,
    ADD COLUMN last_fetched_at  TIMESTAMPTZ;

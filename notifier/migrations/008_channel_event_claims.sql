-- An event a stream has written but not yet seen delivered is claimed, not
-- deleted.
--
-- The SSE loop used to delete the oldest event and then write it. A client
-- that has closed its end is only noticed when a write fails, and the first
-- write after the close still succeeds, so the first event delivered after
-- a listener left was deleted, written into a dead connection, and lost.
-- Now a stream sets claimed_until on the events it writes (other readers
-- skip them until then), deletes them once later writes on the same
-- connection have gone through, and clears the claim when a write fails.
-- A claim left behind by a process that died runs out by itself.
--
-- Additive and nullable: a notifier binary from before this migration
-- reads and writes the table as before (it neither sets nor reads the
-- column), so rolling the image back needs nothing.

ALTER TABLE channel_events ADD COLUMN claimed_until TIMESTAMPTZ;

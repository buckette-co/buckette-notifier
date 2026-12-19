-- Tramaj templates on forwarders.
--
-- template: the forwarder's Tramaj template, in clear (it is not a
-- credential); null means the built-in message. Evaluated at ingress
-- (Notifier.Forward.Ingress) on the real event; a failure sends the built-in
-- message instead and is recorded here, never in consecutive_failures.
--
-- template_set_at: when the template was last set or cleared; setting or
-- clearing it resets template_failures and template_error*.
-- template_failures: evaluations that fell back since template_set_at.
-- template_error / template_error_at: the last failure (at most 500
-- characters), or the last dropped-link warning. A later success does not
-- clear it, so an intermittent failure stays visible.
--
-- metadata: control-plane's, only buckette/-prefixed keys the notifier
-- knows (today buckette/console-url, the user Console's base URL, read
-- through Notifier.Metadata.lookupReserved). Not returned by any route.

ALTER TABLE forwarders
  ADD COLUMN template          TEXT,
  ADD COLUMN template_set_at   TIMESTAMPTZ,
  ADD COLUMN template_failures INTEGER NOT NULL DEFAULT 0,
  ADD COLUMN template_error    TEXT,
  ADD COLUMN template_error_at TIMESTAMPTZ,
  ADD COLUMN metadata          JSONB NOT NULL DEFAULT '{}';

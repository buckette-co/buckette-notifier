-- Discord and PagerDuty forwarders.
--
-- Only the target list changes. A Discord credential is its webhook URL,
-- like Slack's; a PagerDuty credential is the Events API v2 routing key,
-- sealed the same way and added to the body at send time, so
-- forward_outbox.body never holds it. forward_outbox.dedup_key, unused by
-- Slack, carries PagerDuty's buckette:<tenant>:<bucket>:<dimension>.

ALTER TABLE forwarders DROP CONSTRAINT forwarders_target_check;
ALTER TABLE forwarders ADD CONSTRAINT forwarders_target_check
    CHECK (target IN ('slack', 'discord', 'pagerduty'));

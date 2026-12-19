# buckette notifier

The notifier is a small standalone service that receives buckette webhooks and per-request
callbacks on behalf of someone who cannot receive them directly (a CLI behind a NAT, a browser
tab), and hands the events back by long-poll or live feed. It also forwards events to Slack,
Discord and PagerDuty. It has its own database and knows nothing of accounts.

## Where to start

- **Get an account, a tenant and a channel** in the buckette Console,
  https://console.buckette.co. The Console creates a channel for you and shows its address and
  token; you do not run this service to use it. More about buckette: https://buckette.co.
- **Read a channel from a terminal**: `buckette-cli listen` (see `buckette-cli help --topic listen`).
- **What events look like**: buckette-core's events reference, `GET /help/events` on any
  buckette-core.
- **Self-hosting it**: a Postgres database of its own, then `notifier migrate` (applies
  `migrations/`); `notifier` with no argument serves. Configuration is environment variables
  only, read in `app/Main.hs` and listed in `.env.example` (`DATABASE_URL`, `NOTIFIER_PORT`,
  `NOTIFIER_ADMIN_SECRET`, `NOTIFIER_SECRETS_MASTER_KEY`, ...).
  `notifier gen-secret master-key` prints a fresh master key. Keep the master key: losing it
  makes every signed channel refuse deliveries until it is recreated.

## Forwarding to Slack, Discord and PagerDuty

A forwarder renders each event of a signed channel for one target and queues it
(`src/Notifier/Forward/`). Repeated refusals from
one bucket are throttled for Slack and Discord (`Notifier.Forward.Throttle`: one message, then
gaps of 2, 4, 8… minutes, each message counting those held back); what a user sees is in
the events reference, "Refusals in Slack and Discord".

## Security note

Every route is authorized by a secret the caller puts on the request itself (a channel's bearer
token or `?token=`, the unguessable channel id in a delivery URL, or the admin secret), and the
service answers browsers from any origin without credentials. Do not add cookie-based auth to it.

A channel's token is stored as its SHA-256 (`channels.token_hash`, migration 007), never in the
clear, and is shown only once, in the create response; whoever needs it again keeps their own copy
(control-plane encrypted, the Console in browser storage, the CLI in its config).

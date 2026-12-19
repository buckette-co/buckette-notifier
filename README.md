# buckette-notifier

The notifier is a small standalone service that receives
[buckette](https://buckette.co) webhooks and per-request callbacks on behalf
of someone who cannot receive them directly (a CLI behind a NAT, a browser
tab), and hands the events back by long-poll or live feed. It also forwards
events to Slack, Discord and PagerDuty, as built-in messages or through a
[Tramaj](https://github.com/lucasdicioccio/tramaj) template per forwarder.
It has its own Postgres database and knows nothing of accounts.

You do not need to run it to use buckette: the
[buckette Console](https://console.buckette.co) gives you a channel on a
hosted notifier, and [`buckette-cli`](https://github.com/buckette-co/buckette-cli)
`listen` reads one from a terminal. This repository is for reading the code,
self-hosting a notifier, or contributing.

## Layout

| Directory | What it is |
| --- | --- |
| `notifier/` | The service: library, `notifier` executable, unit suite (`notifier-unit`), integration scripts (`notifier/tests/*.py`). Its [README](notifier/README.md) covers running and configuring it. |
| `tramaj-libraries/` | The `buckette/*` Tramaj libraries, the template dialect, and the forwarder template contract (context, contents decoder, limits, starters, sample events), with its corpus (`tramaj-libraries-unit`). buckette's control plane and Console evaluate templates against the same definitions. |
| `crypto-kat/` | Known-answer tests (NIST CAVP subsets, RFC 8032 and RFC 7748 vectors) for the primitives the notifier uses, run at boot and by `notifier selftest`. Not a FIPS 140 claim. |

## Building

GHC 9.10 and cabal 3.10 or later:

```sh
cabal build all
cabal test notifier-unit tramaj-libraries-unit
```

The integration scripts need a Postgres database and a running notifier;
each script's header says what it expects (`NOTIFIER_URL`, the admin
secret, the fake target ports).

## Running

```sh
export DATABASE_URL=postgres://notifier:notifier@localhost:5432/notifier
cabal run exe:notifier -- migrate
cabal run exe:notifier
```

`notifier/.env.example` lists every variable. Signed channels and
forwarders need `NOTIFIER_SECRETS_MASTER_KEY` (`notifier gen-secret
master-key` prints one), and anything reachable by others needs
`NOTIFIER_ADMIN_SECRET`.

## Security

Every route is authorized by a secret the caller puts on the request itself
(a channel's bearer token or `?token=`, the unguessable channel id in a
delivery URL, or the admin secret), and the service answers browsers from
any origin without credentials. Never add cookie-based or other ambient
authentication to it.

To report a vulnerability, write to hello@buckette.co rather than opening
a public issue.

## Licence

Apache License 2.0: see [LICENSE](LICENSE) and [NOTICE](NOTICE).

#!/usr/bin/env python3
"""Forwarders to Discord and PagerDuty.

Runs a fake Discord and a fake PagerDuty on localhost and checks what reaches
them: credential validation, the Discord embed (no mention can ping, the
title escaped, a 429's `retry_after` honoured, a burst folded), and the
PagerDuty Events API v2 bodies (routing key added at send time and never
stored in the outbox, one dedup key per bucket and dimension, severities,
resolve on `bucket.balance_recovered` and on an `overage_cleared` back to
normal, bursts not folded, a test that opens and resolves).

Like the other scripts here, run by hand against a running notifier on a
scratch database, standard library only. The notifier needs
NOTIFIER_ADMIN_SECRET, NOTIFIER_SECRETS_MASTER_KEY, and the two origins
pointing at the fakes this script starts:

    NOTIFIER_FORWARD_DISCORD_ORIGIN=http://127.0.0.1:<discord-port> \\
    NOTIFIER_FORWARD_PAGERDUTY_ORIGIN=http://127.0.0.1:<pagerduty-port> notifier &
    NOTIFIER_URL=http://localhost:<port> NOTIFIER_ADMIN_SECRET=... \\
      FAKE_DISCORD_PORT=<discord-port> FAKE_PAGERDUTY_PORT=<pagerduty-port> \\
      NOTIFIER_TEST_DATABASE_URL=<the notifier's DATABASE_URL> \\
      python3 notifier/tests/test_forwarders_discord_pagerduty.py

NOTIFIER_TEST_DATABASE_URL is optional: with it (and `psql` on PATH), the
script also checks that a queued PagerDuty row holds no routing key.
It takes about a minute.
"""
import hashlib
import hmac
import http.server
import json
import os
import subprocess
import sys
import threading
import time
import urllib.error
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
ADMIN = os.environ.get("NOTIFIER_ADMIN_SECRET")
DISCORD_PORT = int(os.environ.get("FAKE_DISCORD_PORT", "0"))
PD_PORT = int(os.environ.get("FAKE_PAGERDUTY_PORT", "0"))
DB = os.environ.get("NOTIFIER_TEST_DATABASE_URL")

SIGNING_SECRET = "whsec-forwarders-dp-0123456789"
DISCORD = "https://discord.com/api/webhooks/123456789012345678/"
TENANT = "11111111-1111-1111-1111-111111111111"
BUCKET = "22222222-2222-2222-2222-222222222222"

failures = []
received = {}  # Discord: token -> bodies; PagerDuty: routing key -> bodies
paths = {}
lock = threading.Lock()
modes = {}


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


def record(name, body, path):
    with lock:
        received.setdefault(name, []).append(body)
        paths.setdefault(name, []).append(path)
        return len(received[name])


class Fake(http.server.BaseHTTPRequestHandler):
    def answer(self, code, body=b"", headers=None):
        self.send_response(code)
        for k, v in (headers or {}).items():
            self.send_header(k, v)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *args):
        pass

    def body(self):
        n = int(self.headers.get("Content-Length", "0"))
        return json.loads(self.rfile.read(n) or b"null")


class FakeDiscord(Fake):
    def do_POST(self):
        body = self.body()
        name = self.path.rsplit("/", 1)[-1]
        count = record(name, body, self.path)
        if name == "busy" and modes.get("busy", "busy") == "busy":
            # Discord's 429: the wait in the JSON body, no Retry-After header.
            self.answer(429, json.dumps({"message": "You are being rate limited.", "retry_after": 1.2, "global": False}).encode(),
                        {"Content-Type": "application/json"})
        elif name == "gone":
            self.answer(404, b'{"message": "Unknown Webhook", "code": 10015}')
        else:
            self.answer(204)


class FakePagerDuty(Fake):
    def do_POST(self):
        body = self.body()
        key = body.get("routing_key", "<none>") if isinstance(body, dict) else "<none>"
        count = record(key, body, self.path)
        if self.path != "/v2/enqueue":
            self.answer(404, b"not found")
        elif key.startswith("flaky") and count == 1:
            self.answer(500, b'{"status": "error"}')
        elif key.startswith("busy") and modes.get("pdbusy", "busy") == "busy":
            self.answer(429, b"", {"Retry-After": "2"})
        else:
            self.answer(202, json.dumps({"status": "success", "dedup_key": body.get("dedup_key")}).encode())


def got(name):
    with lock:
        return list(received.get(name, []))


def wait_for(pred, secs):
    deadline = time.time() + secs
    while time.time() < deadline:
        if pred():
            return True
        time.sleep(0.25)
    return pred()


def request(method, path, body=None, headers=None, admin=True):
    hdrs = {"Content-Type": "application/json"}
    if admin and ADMIN:
        hdrs["X-Notifier-Admin-Secret"] = ADMIN
    hdrs.update(headers or {})
    raw = body if isinstance(body, (bytes, type(None))) else json.dumps(body).encode()
    req = urllib.request.Request(BASE + path, data=raw, method=method, headers=hdrs)
    try:
        with urllib.request.urlopen(req, timeout=20) as resp:
            data = resp.read()
            return resp.status, (json.loads(data) if data else None)
    except urllib.error.HTTPError as e:
        return e.code, e.read().decode(errors="replace")


def deliver(cid, event, details=None, **extra):
    env = {
        "event": event,
        "tenant_id": TENANT,
        "bucket_id": BUCKET,
        "timestamp": "2026-10-21T10:00:00Z",
        "details": details or {"dimension": "tokens", "level": "critical", "amount": 12, "fraction": 4.5},
        "bucket_metadata": {"buckette/bucket-title": "Agent @everyone <@123> **bold**"},
    }
    env.update(extra)
    raw = json.dumps(env).encode()
    sig = "sha256=" + hmac.new(SIGNING_SECRET.encode(), raw, hashlib.sha256).hexdigest()
    return request("POST", "/ch/" + cid, raw, {"X-Buckette-Signature": sig}, admin=False)


def fwd_path(cid, fid=None, tail=""):
    return "/admin/channels/%s/forwarders" % cid + ("/" + fid if fid else "") + tail


def create(cid, target, secret, events=None, label="#ops"):
    body = {"cfrqTarget": target, "cfrqLabel": label, "cfrqSecret": secret}
    if events is not None:
        body["cfrqEvents"] = events
    return request("POST", fwd_path(cid), body)


def get_fwd(cid, fid):
    status, rows = request("GET", fwd_path(cid))
    return next((r for r in rows if r["frId"] == fid), None) if status == 200 else None


def pd_key(prefix):
    return (prefix + "0" * 32)[:32]


def discord_checks(cid):
    for bad in ["https://evil.example/api/webhooks/1/abc", "http://discord.com/api/webhooks/1/abc",
                "https://discord.com.evil.example/api/webhooks/1/abc", "https://discord.com/api/webhooks/1/",
                "https://discord.com/api/webhooks/abc/def", "https://discord.com/api/webhooks/1/abc/github",
                "https://discord.com/api/webhooks/1/abc?wait=true", "https://hooks.slack.com/services/T/B/x"]:
        status, body = create(cid, "discord", bad)
        check(status == 400 and bad not in str(body), "not a Discord webhook URL is 400: %s (got %s)" % (bad, status))

    status, ok = create(cid, "discord", DISCORD + "ok-Tok_en")
    check(status == 200 and ok["frTarget"] == "discord", "a Discord forwarder is created (got %s %r)" % (status, ok))
    check("ok-Tok_en" not in json.dumps(ok) and ok["frSecretHint"] == "discord.com/…k_en",
          "... without the credential in the response, with a hint (%s)" % ok.get("frSecretHint"))
    check("bucket.low_balance" in ok["frEffectiveEvents"] and "bucket.balance_recovered" in ok["frEffectiveEvents"],
          "... and the Slack-like default event set")
    status, legacy = create(cid, "discord", "https://discordapp.com/api/webhooks/42/legacy", events=["bucket.depleted"])
    check(status == 200, "a discordapp.com webhook URL is accepted (got %s)" % status)

    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got("ok-Tok_en")) >= 1, 10), "a critical balance reaches Discord")
    m = got("ok-Tok_en")[0] if got("ok-Tok_en") else {}
    check(paths.get("ok-Tok_en", [""])[0] == "/api/webhooks/123456789012345678/ok-Tok_en", "... on the webhook's path")
    check(m.get("allowed_mentions") == {"parse": []}, "... with no mention allowed to ping")
    embed = (m.get("embeds") or [{}])[0]
    check("Critical balance" in embed.get("title", ""), "... the level as the embed title (%r)" % embed.get("title"))
    check(embed.get("color") == 0xE01E5A, "... and its colour (%r)" % embed.get("color"))
    desc = embed.get("description", "")
    check("\\@everyone" in desc and "\\*\\*bold\\*\\*" in desc and "\\<\\@123\\>" in desc,
          "... the tenant's title escaped for Discord markdown: %r" % desc)
    check("`tokens`: 12 left (4.5% of max)" in desc, "... the balance line: %r" % desc)
    check(embed.get("timestamp", "").startswith("2026-10-21T10:00:00") and TENANT in embed.get("footer", {}).get("text", ""),
          "... the event's time and the tenant")

    deliver(cid, "bucket.depleted")
    check(wait_for(lambda: len(got("legacy")) >= 1, 10), "a discordapp.com forwarder receives its event")
    check(paths.get("legacy", [""])[0] == "/api/webhooks/42/legacy", "... on its path")

    status, body = request("POST", fwd_path(cid, ok["frId"], "/test"))
    check(status == 200 and body["tfrOk"] and body["tfrStatus"] == 204, "the test route reaches Discord (%s %r)" % (status, body))

    # A 429 with retry_after in the body pauses; the burst behind it is folded.
    status, busy = create(cid, "discord", DISCORD + "busy", events=["bucket.low_balance"])
    deliver(cid, "bucket.low_balance", {"dimension": "tokens", "level": "low", "amount": 30, "fraction": 20})
    check(wait_for(lambda: len(got("busy")) >= 1, 10), "a Discord 429 is received")
    row = get_fwd(cid, busy["frId"])
    check(row and row["frPausedUntil"], "... and its body's retry_after pauses the forwarder (%r)" % (row and row["frPausedUntil"]))
    modes["busy"] = "ok"
    for _ in range(24):
        deliver(cid, "bucket.low_balance", {"dimension": "tokens", "level": "low", "amount": 30, "fraction": 20})
    check(wait_for(lambda: len(got("busy")) >= 7, 70), "after the pause, the burst is sent")
    time.sleep(3)
    after = got("busy")[1:]
    check(len(after) == 6, "25 rows due at once: 5 embeds and one summary (%d)" % len(after))
    check(after and "20 more events" in json.dumps(after[-1]), "... the summary counts the rest")

    # A deleted webhook answers 404: refused, counted.
    status, gone = create(cid, "discord", DISCORD + "gone", events=["bucket.overage"])
    deliver(cid, "bucket.overage")
    check(wait_for(lambda: "Unknown Webhook" in ((get_fwd(cid, gone["frId"]) or {}).get("frLastError") or ""), 10),
          "a 404 from Discord is recorded as the forwarder's error")


def pagerduty_checks(cid):
    for bad in ["https://events.pagerduty.com/v2/enqueue", "short", "a" * 65, "key with spaces 0123456789abcdef"]:
        status, body = create(cid, "pagerduty", bad)
        check(status == 400, "not a routing key is 400: %s (got %s)" % (bad[:40], status))

    key = pd_key("R0ok")
    status, ok = create(cid, "pagerduty", key)
    check(status == 200 and ok["frTarget"] == "pagerduty", "a PagerDuty forwarder is created (got %s %r)" % (status, ok))
    check(key not in json.dumps(ok) and ok["frSecretHint"] == "routing key …" + key[-4:], "... the key is not returned, a hint is (%s)" % ok.get("frSecretHint"))
    check(sorted(ok["frEffectiveEvents"]) == sorted(["bucket.critical_balance", "bucket.depleted", "bucket.overage",
                                                     "bucket.overage_cleared", "bucket.balance_recovered",
                                                     "bucket.depletion_projected"]),
          "... and its default event set: %r" % ok["frEffectiveEvents"])
    dedup = "buckette:%s:%s:tokens" % (TENANT, BUCKET)

    deliver(cid, "bucket.low_balance", {"dimension": "tokens", "level": "low", "amount": 30, "fraction": 20})
    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got(key)) >= 1, 10), "a critical balance reaches PagerDuty")
    m = got(key)[0] if got(key) else {}
    check(m.get("routing_key") == key and m.get("event_action") == "trigger" and m.get("dedup_key") == dedup,
          "... a trigger with the routing key and the bucket/dimension dedup key (%r)" % {k: m.get(k) for k in ("event_action", "dedup_key")})
    p = m.get("payload", {})
    check(p.get("severity") == "error" and p.get("class") == "bucket.critical_balance", "... severity error")
    check(p.get("summary", "").startswith("Agent @everyone <@123> **bold**: Critical balance — tokens 12 left (4.5% of max)"),
          "... the summary as plain text: %r" % p.get("summary"))
    check(p.get("custom_details", {}).get("bucket_id") == BUCKET and p.get("source") == "buckette tenant " + TENANT,
          "... the envelope as custom_details, the tenant as source")
    check(p.get("timestamp", "").startswith("2026-10-21T10:00:00"), "... and the event's time")

    deliver(cid, "bucket.depleted", {"dimension": "tokens", "level": "depleted", "amount": 0, "fraction": 0})
    check(wait_for(lambda: len(got(key)) >= 2, 10), "depleted is sent")
    m = got(key)[1] if len(got(key)) > 1 else {}
    check(m.get("dedup_key") == dedup and m.get("payload", {}).get("severity") == "critical",
          "... on the same incident, severity critical")

    deliver(cid, "bucket.overage_cleared", {"dimension": "tokens", "level": "low", "amount": 3, "fraction": 2})
    deliver(cid, "bucket.balance_recovered", {"dimension": "tokens", "previous_level": "critical", "level": "normal", "amount": 80, "fraction": 80})
    check(wait_for(lambda: len(got(key)) >= 3, 10), "balance_recovered is sent")
    time.sleep(2)
    msgs = got(key)
    check(len(msgs) == 3, "an overage_cleared still at low, and the low balance (not in the set), send nothing (%d)" % len(msgs))
    m = msgs[2] if len(msgs) > 2 else {}
    check(m.get("event_action") == "resolve" and m.get("dedup_key") == dedup and m.get("routing_key") == key,
          "balance_recovered resolves the incident (%r)" % m)

    deliver(cid, "bucket.overage_cleared", {"dimension": "gpu", "level": "normal", "amount": 0, "fraction": 0})
    check(wait_for(lambda: len(got(key)) >= 4, 10), "an overage_cleared back to normal is sent")
    m = got(key)[3] if len(got(key)) > 3 else {}
    check(m.get("event_action") == "resolve" and m.get("dedup_key") == "buckette:%s:%s:gpu" % (TENANT, BUCKET),
          "... as a resolve of that dimension's incident")

    status, body = request("POST", fwd_path(cid, ok["frId"], "/test"))
    check(status == 200 and body["tfrOk"] and body["tfrStatus"] == 202, "the test route reaches PagerDuty (%s %r)" % (status, body))
    tests = got(key)[4:]
    check(len(tests) == 2 and tests[0]["event_action"] == "trigger" and tests[0]["payload"]["severity"] == "info"
          and tests[1]["event_action"] == "resolve" and tests[0]["dedup_key"] == tests[1]["dedup_key"],
          "... an info trigger, then its resolve")

    # A 5xx keeps the row queued; the queued row holds no routing key.
    flaky = pd_key("flaky")
    status, fl = create(cid, "pagerduty", flaky, events=["bucket.depleted"])
    deliver(cid, "bucket.depleted", {"dimension": "tokens", "level": "depleted", "amount": 0, "fraction": 0})
    check(wait_for(lambda: len(got(flaky)) >= 1, 10), "a PagerDuty 500 is received")
    row = get_fwd(cid, fl["frId"])
    check(row and row["frQueued"] == 1, "... and the row stays queued")
    if DB:
        out = subprocess.run(["psql", DB, "-Atc", "select body::text || ' ' || coalesce(dedup_key, '') from forward_outbox"],
                             capture_output=True, text=True)
        check(out.returncode == 0 and flaky not in out.stdout and "buckette:%s" % TENANT in out.stdout,
              "... with its dedup key and without the routing key (%r)" % out.stdout[:200])

    # A burst is not folded: every event is sent.
    busy = pd_key("busy")
    status, bz = create(cid, "pagerduty", busy, events=["bucket.critical_balance"])
    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got(busy)) >= 1, 10), "a PagerDuty 429 is received")
    modes["pdbusy"] = "ok"
    for i in range(24):
        deliver(cid, "bucket.critical_balance", {"dimension": "d%02d" % i, "level": "critical", "amount": 1, "fraction": 1})
    check(wait_for(lambda: len(got(busy)) >= 26, 60), "after the pause, all 25 are sent, none folded (%d)" % (len(got(busy)) - 1))
    check(all(b.get("event_action") == "trigger" for b in got(busy)), "... each one a trigger")


def main():
    if not BASE or not ADMIN or not DISCORD_PORT or not PD_PORT:
        print("set NOTIFIER_URL, NOTIFIER_ADMIN_SECRET, FAKE_DISCORD_PORT and FAKE_PAGERDUTY_PORT", file=sys.stderr)
        return 2
    servers = [http.server.ThreadingHTTPServer(("127.0.0.1", DISCORD_PORT), FakeDiscord),
               http.server.ThreadingHTTPServer(("127.0.0.1", PD_PORT), FakePagerDuty)]
    for s in servers:
        threading.Thread(target=s.serve_forever, daemon=True).start()

    status, signed = request("POST", "/channels", {"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
    assert status == 200, signed
    cid = signed["ccrChannelId"]
    status, signed2 = request("POST", "/channels", {"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
    cid2 = signed2["ccrChannelId"]

    discord_checks(cid)
    pagerduty_checks(cid2)

    for s in servers:
        s.shutdown()
    if failures:
        print("\n%d check(s) failed" % len(failures))
        return 1
    print("\nall checks passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

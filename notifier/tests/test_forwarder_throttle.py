#!/usr/bin/env python3
"""The per-bucket throttle on repeated refusals.

A Slack forwarder with the default event set hears a refusal storm from one
bucket: it posts the first refusal only, posts every refusal from another
bucket and every alert, and the next refusal after the 2-minute gap carries
"+N more like this since ...". The preview of a refusal says what the
throttle does.

Run like test_forwarders.py, against a notifier on a scratch database:

    NOTIFIER_FORWARD_SLACK_ORIGIN=http://127.0.0.1:<fake-port> notifier &
    NOTIFIER_URL=http://localhost:<port> NOTIFIER_ADMIN_SECRET=... \\
      FAKE_SLACK_PORT=<fake-port> python3 notifier/tests/test_forwarder_throttle.py

With NOTIFIER_DATABASE_URL set (that scratch database), the gap is not
waited out: the script moves the throttle's clock back 3 minutes with psql.
Without it, that part waits 2 minutes.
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
FAKE_PORT = int(os.environ.get("FAKE_SLACK_PORT", "0"))
DB = os.environ.get("NOTIFIER_DATABASE_URL")

SIGNING_SECRET = "whsec-throttle-0123456789"
HOOK = "https://hooks.slack.com/services/T000/B000/"
BUCKET_A = "22222222-2222-2222-2222-22222222aaaa"
BUCKET_B = "22222222-2222-2222-2222-22222222bbbb"

failures = []
received = {}
lock = threading.Lock()


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


class FakeSlack(http.server.BaseHTTPRequestHandler):
    def do_POST(self):
        n = int(self.headers.get("Content-Length", "0"))
        body = json.loads(self.rfile.read(n) or b"null")
        with lock:
            received.setdefault(self.path.rsplit("/", 1)[-1], []).append(body)
        self.send_response(200)
        self.send_header("Content-Length", "2")
        self.end_headers()
        self.wfile.write(b"ok")

    def log_message(self, *args):
        pass


def got(name):
    with lock:
        return list(received.get(name, []))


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


def deliver(cid, event, bucket):
    env = {
        "event": event,
        "tenant_id": "11111111-1111-1111-1111-111111111111",
        "bucket_id": bucket,
        "timestamp": "2026-12-06T10:00:00Z",
        "details": {"dimension": "pages", "level": "critical", "amount": 0, "fraction": 0,
                    "requested": {"pages": 20}, "shortfall": {"pages": 20}, "available": {},
                    "mode": "strict", "idempotency_key": "k"},
        "bucket_metadata": {"buckette/bucket-title": "Harbor Insurance"},
    }
    raw = json.dumps(env).encode()
    sig = "sha256=" + hmac.new(SIGNING_SECRET.encode(), raw, hashlib.sha256).hexdigest()
    return request("POST", "/ch/" + cid, raw, {"X-Buckette-Signature": sig}, admin=False)


def settle(name, secs=6):
    """Waits until the count stops moving for a few seconds."""
    last, stable_since = -1, time.time()
    deadline = time.time() + 60
    while time.time() < deadline:
        n = len(got(name))
        if n != last:
            last, stable_since = n, time.time()
        elif time.time() - stable_since >= secs:
            return n
        time.sleep(0.25)
    return len(got(name))


def main():
    if not BASE or not FAKE_PORT or not ADMIN:
        print("set NOTIFIER_URL, NOTIFIER_ADMIN_SECRET and FAKE_SLACK_PORT", file=sys.stderr)
        return 2
    server = http.server.ThreadingHTTPServer(("127.0.0.1", FAKE_PORT), FakeSlack)
    threading.Thread(target=server.serve_forever, daemon=True).start()

    status, signed = request("POST", "/channels", {"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
    assert status == 200, signed
    cid = signed["ccrChannelId"]
    status, fwd = request("POST", "/admin/channels/%s/forwarders" % cid,
                          {"cfrqTarget": "slack", "cfrqLabel": "#ops", "cfrqSecret": HOOK + "storm"})
    check(status == 200 and "bucket.consume_shortfall" in fwd["frEffectiveEvents"],
          "a Slack forwarder with the default set hears consume shortfalls")

    # --- A storm from one bucket ---------------------------------------------
    for _ in range(20):
        status, _ = deliver(cid, "bucket.consume_shortfall", BUCKET_A)
        check(status == 200, "a refusal is accepted by the channel") if status != 200 else None
    deliver(cid, "bucket.consume_shortfall", BUCKET_B)
    for _ in range(3):
        deliver(cid, "bucket.critical_balance", BUCKET_A)
    n = settle("storm")
    msgs = got("storm")
    texts = [json.dumps(m) for m in msgs]
    shortfalls = [t for t in texts if "lack of budget" in t or "refused" in t.lower()]
    check(n == 5, "20 refusals from A, 1 from B and 3 alerts from A post 5 messages, not 24 (got %d)" % n)
    check(len([t for t in texts if "Critical balance" in t]) == 3, "... every alert is posted")
    check(len(shortfalls) == 2, "... one refusal per bucket (got %d)" % len(shortfalls))
    check(not any("more like this" in t for t in texts), "... and the first of each says nothing held back yet")

    # --- After the gap --------------------------------------------------------
    if DB:
        r = subprocess.run(["psql", DB, "-v", "ON_ERROR_STOP=1", "-qc",
                            "UPDATE forward_throttle SET last_sent_at = last_sent_at - interval '3 minutes', "
                            "held_since = held_since - interval '3 minutes', "
                            "last_seen_at = last_seen_at - interval '3 minutes' "
                            "WHERE forwarder_id = '%s'" % fwd["frId"]], capture_output=True, text=True)
        check(r.returncode == 0, "the throttle's clock moved back 3 minutes (%s)" % r.stderr.strip())
    else:
        print("     (NOTIFIER_DATABASE_URL unset: waiting out the 2-minute gap)")
        time.sleep(125)
    deliver(cid, "bucket.consume_shortfall", BUCKET_A)
    n2 = settle("storm")
    check(n2 == n + 1, "the next refusal after the gap is posted (%d -> %d)" % (n, n2))
    last = json.dumps(got("storm")[-1])
    check("+19 more like this since" in last, "... and says how many were held back: %s" % last[-300:])
    check("at most every 4 min" in last, "... and the gap now (4 min)")
    deliver(cid, "bucket.consume_shortfall", BUCKET_A)
    check(settle("storm") == n2, "a refusal right after it is held back again")

    # --- The preview ------------------------------------------------------------
    status, p = request("POST", "/admin/forwarders/preview", {"target": "slack", "event": "bucket.consume_shortfall"})
    check(status == 200 and p.get("throttle") and "+12 more like this" in json.dumps(p.get("body")),
          "the preview of a refusal shows the held-back line and says what the throttle does")
    status, p = request("POST", "/admin/forwarders/preview", {"target": "slack", "event": "bucket.critical_balance"})
    check(status == 200 and p.get("throttle") is None, "the preview of an alert has no throttle")

    request("DELETE", "/admin/channels/%s/forwarders/%s" % (cid, fwd["frId"]))
    server.shutdown()
    print("\n%d failure(s)" % len(failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())

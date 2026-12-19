#!/usr/bin/env python3
"""Forwarders: a signed channel's events rendered for Slack and sent from an outbox.

Runs a fake Slack on localhost and checks what reaches it: the admin routes
and their rules, ingress rendering, the event filter, retries, the 429 pause,
folding a burst into a summary, and disabling a forwarder after three
refusals in a row.

Like the other scripts here, run by hand against a running notifier on a
scratch database, standard library only. The notifier needs
NOTIFIER_ADMIN_SECRET, NOTIFIER_SECRETS_MASTER_KEY, and
NOTIFIER_FORWARD_SLACK_ORIGIN pointing at the fake Slack this script starts:

    NOTIFIER_FORWARD_SLACK_ORIGIN=http://127.0.0.1:<fake-port> notifier &
    NOTIFIER_URL=http://localhost:<port> NOTIFIER_ADMIN_SECRET=... \\
      FAKE_SLACK_PORT=<fake-port> python3 notifier/tests/test_forwarders.py

It takes about a minute: the 429 case waits out the 30s minimum backoff.
"""
import hashlib
import hmac
import http.server
import json
import os
import sys
import threading
import time
import urllib.error
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
ADMIN = os.environ.get("NOTIFIER_ADMIN_SECRET")
FAKE_PORT = int(os.environ.get("FAKE_SLACK_PORT", "0"))

SIGNING_SECRET = "whsec-forwarders-0123456789"
HOOK = "https://hooks.slack.com/services/T000/B000/"

failures = []
received = {}  # path -> list of bodies
lock = threading.Lock()
modes = {"switch": "busy"}


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


class FakeSlack(http.server.BaseHTTPRequestHandler):
    def do_POST(self):
        n = int(self.headers.get("Content-Length", "0"))
        body = json.loads(self.rfile.read(n) or b"null")
        name = self.path.rsplit("/", 1)[-1]
        with lock:
            received.setdefault(name, []).append(body)
            count = len(received[name])
        if name == "gone":
            self.answer(404, b"no_service")
        elif name == "flaky" and count == 1:
            self.answer(500, b"oops")
        elif name == "switch" and modes["switch"] == "busy":
            self.answer(429, b"rate_limited", {"Retry-After": "2"})
        else:
            self.answer(200, b"ok")

    def answer(self, code, body, headers=None):
        self.send_response(code)
        for k, v in (headers or {}).items():
            self.send_header(k, v)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *args):
        pass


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


def deliver(cid, event, secret=SIGNING_SECRET, **extra):
    env = {
        "event": event,
        "tenant_id": "11111111-1111-1111-1111-111111111111",
        "bucket_id": "22222222-2222-2222-2222-222222222222",
        "timestamp": "2026-10-21T10:00:00Z",
        "details": {"dimension": "tokens", "level": "critical", "amount": 12, "fraction": 4.5},
        "bucket_metadata": {"buckette/bucket-title": "Agent <!channel> & co"},
    }
    env.update(extra)
    raw = json.dumps(env).encode()
    sig = "sha256=" + hmac.new(secret.encode(), raw, hashlib.sha256).hexdigest()
    return request("POST", "/ch/" + cid, raw, {"X-Buckette-Signature": sig}, admin=False)


def fwd_path(cid, fid=None, tail=""):
    return "/admin/channels/%s/forwarders" % cid + ("/" + fid if fid else "") + tail


def create_fwd(cid, name, events=None, label="#ops"):
    body = {"cfrqTarget": "slack", "cfrqLabel": label, "cfrqSecret": HOOK + name}
    if events is not None:
        body["cfrqEvents"] = events
    return request("POST", fwd_path(cid), body)


def get_fwd(cid, fid):
    status, rows = request("GET", fwd_path(cid))
    return next((r for r in rows if r["frId"] == fid), None) if status == 200 else None


def main():
    if not BASE or not FAKE_PORT or not ADMIN:
        print("set NOTIFIER_URL, NOTIFIER_ADMIN_SECRET and FAKE_SLACK_PORT", file=sys.stderr)
        return 2
    server = http.server.ThreadingHTTPServer(("127.0.0.1", FAKE_PORT), FakeSlack)
    threading.Thread(target=server.serve_forever, daemon=True).start()

    status, signed = request("POST", "/channels", {"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
    assert status == 200, signed
    cid, token = signed["ccrChannelId"], signed["ccrToken"]
    status, plain = request("POST", "/channels", {"ccrqKind": "buckette"})
    pcid = plain["ccrChannelId"]

    # --- Admin routes and their rules ---------------------------------------
    status, _ = request("GET", fwd_path(cid), admin=False)
    check(status == 403, "without the admin secret: 403 (got %s)" % status)
    status, _ = request("GET", fwd_path(cid), headers={"Authorization": "Bearer " + token}, admin=False)
    check(status == 403, "a channel token does not reach the forwarder routes (got %s)" % status)
    status, _ = create_fwd(pcid, "ok")
    check(status == 409, "an unsigned channel takes no forwarder: 409 (got %s)" % status)
    status, _ = request("GET", fwd_path("not-a-uuid"))
    check(status == 404, "a malformed channel id is 404 (got %s)" % status)
    for bad in ["https://evil.example/services/T/B/x", "http://hooks.slack.com/services/T/B/x",
                "https://hooks.slack.com.evil.example/services/x", "https://hooks.slack.com/services/",
                "https://hooks.slack.com/services/T/B/x?y=1", "https://hooks.slack.com/services/T//x"]:
        status, body = request("POST", fwd_path(cid), {"cfrqTarget": "slack", "cfrqLabel": "x", "cfrqSecret": bad})
        check(status == 400 and bad not in str(body), "a credential that is not a Slack webhook URL is 400: %s (got %s)" % (bad, status))
    status, _ = request("POST", fwd_path(cid), {"cfrqTarget": "opsgenie", "cfrqLabel": "x", "cfrqSecret": HOOK + "ok"})
    check(status == 400, "an unknown target is 400 (got %s)" % status)
    status, _ = request("POST", fwd_path(cid), {"cfrqTarget": "discord", "cfrqLabel": "x", "cfrqSecret": HOOK + "ok"})
    check(status == 400, "a Slack URL is not a Discord credential: 400 (got %s)" % status)
    status, _ = create_fwd(cid, "ok", events=["Not An Event"])
    check(status == 400, "a malformed event name is 400 (got %s)" % status)
    status, _ = create_fwd(cid, "ok", label="   ")
    check(status == 400, "a blank label is 400 (got %s)" % status)

    status, ok = create_fwd(cid, "ok")
    check(status == 200 and ok["frEnabled"] and ok["frEvents"] == [], "a Slack forwarder is created (got %s)" % status)
    check(HOOK + "ok" not in json.dumps(ok) and "T000" not in json.dumps(ok), "... and its response does not carry the credential")
    check(ok["frSecretHint"].endswith("B000/ok"[-4:]), "... it shows a hint (%s)" % ok["frSecretHint"])
    check("bucket.critical_balance" in ok["frEffectiveEvents"] and "bucket.depletion_projected" in ok["frEffectiveEvents"]
          and "bucket.consumed" not in ok["frEffectiveEvents"],
          "... and the default event set")
    status, rows = request("GET", fwd_path(cid))
    check(status == 200 and len(rows) == 1 and HOOK not in json.dumps(rows), "the list has it, without the credential")
    fid = ok["frId"]

    # --- Ingress and egress ---------------------------------------------------
    status, _ = deliver(cid, "bucket.consumed")
    check(status == 200, "an event outside the set is accepted by the channel")
    status, _ = deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got("ok")) >= 1, 10), "a critical balance reaches Slack")
    time.sleep(3)
    msgs = got("ok")
    check(len(msgs) == 1, "... and only it: the consumed event was not forwarded (%d messages)" % len(msgs))
    if msgs:
        m = msgs[0]
        text = json.dumps(m)
        check("blocks" in m and "text" in m, "the message has text and blocks")
        check("Critical balance" in text and "12 left" in text and "4.5% of max" in text, "... level, amount and fraction")
        check("&lt;!channel&gt; &amp; co" in text and "<!channel>" not in text, "... the title escaped for mrkdwn: %s" % text)
    row = get_fwd(cid, fid)
    check(row and row["frLastOkAt"] and row["frQueued"] == 0, "last success recorded, nothing queued")

    status, _ = deliver(cid, "bucket.critical_balance", secret="wrong-secret-0123456789")
    check(status == 401, "a mis-signed delivery is refused (got %s)" % status)
    time.sleep(3)
    check(len(got("ok")) == 1, "... and forwards nothing")

    status, body = request("PATCH", fwd_path(cid, fid), {"ufrqEvents": ["bucket.consumed"]})
    check(status == 200 and body["frEffectiveEvents"] == ["bucket.consumed"], "PATCH replaces the event list")
    deliver(cid, "bucket.consumed", details={"tag": "ConsumeSuccess"})
    check(wait_for(lambda: len(got("ok")) == 2, 10), "... and the newly listed event is forwarded")

    status, body = request("POST", fwd_path(cid, fid, "/test"))
    check(status == 200 and body["tfrOk"] and body["tfrStatus"] == 200, "the test route sends a sample (got %s %r)" % (status, body))
    # The sample of the first event the forwarder sends (bucket.consumed
    # here), in the built-in message's words.
    check("Budget was consumed" in got("ok")[-1].get("text", "") and "Nightly crawl" in got("ok")[-1].get("text", ""),
          "... which is the sample of its first event, in words (%r)" % got("ok")[-1].get("text"))

    # --- Retry on a 5xx -------------------------------------------------------
    status, flaky = create_fwd(cid, "flaky", events=["bucket.depleted"])
    deliver(cid, "bucket.depleted")
    check(wait_for(lambda: len(got("flaky")) >= 1, 10), "a 500 is received once")
    row = get_fwd(cid, flaky["frId"])
    check(row and row["frQueued"] == 1 and "HTTP 500" in (row["frLastError"] or ""), "... the row stays queued with last_error (%r)" % (row and row["frLastError"]))
    check(wait_for(lambda: len(got("flaky")) >= 2, 45), "... and is retried after the 30s backoff")
    row = get_fwd(cid, flaky["frId"])
    check(row and row["frQueued"] == 0 and row["frLastOkAt"], "... then sent")

    # --- 429 pauses the forwarder; a burst behind it is folded -----------------
    status, sw = create_fwd(cid, "switch", events=["bucket.low_balance"])
    deliver(cid, "bucket.low_balance")
    check(wait_for(lambda: len(got("switch")) >= 1, 10), "a 429 is received")
    row = get_fwd(cid, sw["frId"])
    check(row and row["frPausedUntil"], "... and pauses the forwarder (%r)" % (row and row["frPausedUntil"]))
    modes["switch"] = "ok"
    for i in range(24):
        deliver(cid, "bucket.low_balance")
    time.sleep(3)
    check(len(got("switch")) == 1, "nothing is sent during the pause")
    check(wait_for(lambda: len(got("switch")) >= 7, 50), "after the pause, the burst is sent")
    time.sleep(3)
    after = got("switch")[1:]
    check(len(after) == 6, "25 rows due at once: 5 messages and one summary (%d)" % len(after))
    check(after and "20 more events" in json.dumps(after[-1]), "... the summary counts the rest (%s)" % (after and after[-1].get("text")))

    # --- Refusals disable --------------------------------------------------------
    status, gone = create_fwd(cid, "gone", events=["bucket.overage"])
    gid = gone["frId"]
    for i in range(3):
        deliver(cid, "bucket.overage")
    check(wait_for(lambda: not (get_fwd(cid, gid) or {}).get("frEnabled", True), 15), "three 404s in a row disable the forwarder")
    row = get_fwd(cid, gid)
    check(row and "no_service" in (row["frDisabledReason"] or ""), "... with the reason (%r)" % (row and row["frDisabledReason"]))
    deliver(cid, "bucket.overage")
    time.sleep(3)
    check(len(got("gone")) == 3, "a disabled forwarder queues and sends nothing (%d)" % len(got("gone")))
    status, body = request("PATCH", fwd_path(cid, gid), {"ufrqEnabled": True})
    check(status == 200 and body["frEnabled"] and body["frDisabledReason"] is None, "enabling clears the reason")
    status, body = request("PATCH", fwd_path(cid, gid), {"ufrqSecret": HOOK + "ok2"})
    check(status == 200 and body["frSecretHint"].endswith("/ok2"), "the credential is replaced (hint %s)" % (body.get("frSecretHint") if isinstance(body, dict) else body))
    status, body = request("POST", fwd_path(cid, gid, "/test"))
    check(status == 200 and body["tfrOk"] and len(got("ok2")) == 1, "... and the test reaches the new one")

    # --- Delete -------------------------------------------------------------------
    status, _ = request("DELETE", fwd_path(cid, gid))
    check(status == 200, "DELETE removes a forwarder (got %s)" % status)
    status, _ = request("DELETE", fwd_path(cid, gid))
    check(status == 404, "... a second DELETE is 404 (got %s)" % status)
    status, _ = request("DELETE", fwd_path(pcid, fid))
    check(status == 404, "a forwarder is not reachable through another channel (got %s)" % status)

    # The channel's own queue is untouched by forwarding.
    status, body = request("GET", "/ch/%s/poll?maxWaitSecs=1" % cid, headers={"Authorization": "Bearer " + token}, admin=False)
    check(status == 200 and body["prEvent"] is not None, "the channel's poll queue still holds the events")

    server.shutdown()
    if failures:
        print("\n%d check(s) failed" % len(failures))
        return 1
    print("\nall checks passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

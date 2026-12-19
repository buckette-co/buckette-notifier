#!/usr/bin/env python3
"""Signed channels: a channel created with a secret takes signed deliveries only.

Forwarders need signed deliveries, so that nobody can spoof one. A "buckette" channel created with a
`ccrqSecret` refuses, with a 401, a delivery whose X-Buckette-Signature is
missing or is not
`sha256=<hex HMAC-SHA256 of the raw body>`; it still echoes an unsigned
verification challenge, because buckette-core sends challenges unsigned. A
channel without a secret behaves exactly as before.

Like the other scripts here, run by hand against a running notifier on a
scratch database, standard library only:

    NOTIFIER_URL=http://localhost:<port> \\
      python3 notifier/tests/test_signed_channel.py

The notifier must have NOTIFIER_SECRETS_MASTER_KEY set. Set
NOTIFIER_EXPECT_NO_MASTER_KEY=1 instead to run the half that checks a
notifier without one (creating a signed channel answers 503).
NOTIFIER_ADMIN_SECRET is sent when set.
"""
import hashlib
import hmac
import json
import os
import sys
import urllib.error
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
SECRET = os.environ.get("NOTIFIER_ADMIN_SECRET")
NO_KEY = os.environ.get("NOTIFIER_EXPECT_NO_MASTER_KEY") == "1"

SIGNING_SECRET = "whsec-0123456789abcdef"

failures = []


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


def request(method, path, raw=None, headers=None):
    hdrs = {"Content-Type": "application/json"}
    if SECRET:
        hdrs["X-Notifier-Admin-Secret"] = SECRET
    hdrs.update(headers or {})
    req = urllib.request.Request(BASE + path, data=raw, method=method, headers=hdrs)
    try:
        with urllib.request.urlopen(req, timeout=10) as resp:
            body = resp.read()
            return resp.status, (json.loads(body) if body else None)
    except urllib.error.HTTPError as e:
        return e.code, e.read().decode(errors="replace")


def create(body):
    return request("POST", "/channels", json.dumps(body).encode())


def sign(secret, raw):
    return "sha256=" + hmac.new(secret.encode(), raw, hashlib.sha256).hexdigest()


def deliver(channel_id, raw, headers=None):
    return request("POST", "/ch/" + channel_id, raw, headers)


def poll(channel_id, token):
    status, body = request(
        "GET", "/ch/%s/poll?maxWaitSecs=1" % channel_id,
        headers={"Authorization": "Bearer " + token},
    )
    return body.get("prEvent") if status == 200 else ("HTTP %d" % status)


def admin_row(channel_id):
    status, rows = request("GET", "/admin/channels")
    if status != 200:
        return None
    return next((r for r in rows if r["cdrChannelId"] == channel_id), None)


def main_without_key():
    status, body = create({"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
    check(status == 503, "without a master key, a signed channel is refused with 503 (got %s)" % status)
    status, body = create({"ccrqKind": "buckette"})
    check(status == 200 and body["ccrSigned"] is False, "... and an unsigned one is still created")
    status, _ = deliver(body["ccrChannelId"], b'{"event":"x"}')
    check(status == 200, "... which takes an unsigned delivery (got %s)" % status)
    # A signed channel left by an earlier run with a key, if the database has
    # one: its deliveries are refused, never accepted unchecked.
    status, rows = request("GET", "/admin/channels")
    signed = [r for r in rows if r.get("cdrSigned")] if status == 200 else []
    if signed:
        status, _ = deliver(signed[0]["cdrChannelId"], b'{"event":"x"}')
        check(status == 503, "a delivery to a signed channel is refused with 503 (got %s)" % status)
    else:
        print("skip no signed channel in this database to deliver to")


def main_with_key():
    # Creation rules.
    status, _ = create({"ccrqKind": "none", "ccrqSecret": SIGNING_SECRET})
    check(status == 400, 'a secret on a "none" channel is refused with 400 (got %s)' % status)
    status, _ = create({"ccrqKind": "buckette", "ccrqSecret": "short"})
    check(status == 400, "a secret shorter than 16 characters is refused with 400 (got %s)" % status)

    status, signed = create({"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
    check(status == 200 and signed["ccrSigned"] is True, "a signed buckette channel is created, ccrSigned true")
    check(SIGNING_SECRET not in json.dumps(signed), "... and the response does not carry the secret")
    cid, token = signed["ccrChannelId"], signed["ccrToken"]
    row = admin_row(cid)
    check(row is not None and row.get("cdrSigned") is True, "GET /admin/channels says cdrSigned true")
    check(SIGNING_SECRET not in json.dumps(row), "... and does not carry the secret")

    # Byte-exact body, with whitespace a re-encoding would not reproduce.
    raw = b'{ "event": "bucket.depleted",  "bucket_id": "b-1" }'

    status, body = deliver(cid, raw)
    check(status == 401, "an unsigned delivery to a signed channel is 401 (got %s)" % status)
    status, body = deliver(cid, raw, {"X-Buckette-Signature": sign("not-the-secret-at-all", raw)})
    check(status == 401, "a delivery signed with another secret is 401 (got %s)" % status)
    status, body = deliver(cid, raw, {"X-Buckette-Signature": sign(SIGNING_SECRET, raw + b" ")})
    check(status == 401, "a signature over different bytes is 401 (got %s)" % status)
    status, body = deliver(cid, raw, {"X-Buckette-Signature": "garbage"})
    check(status == 401, "a malformed signature header is 401 (got %s)" % status)
    check(poll(cid, token) is None, "nothing refused reached the queue")

    status, body = deliver(cid, raw, {"X-Buckette-Signature": sign(SIGNING_SECRET, raw)})
    check(status == 200 and body == {}, "a correctly signed delivery is accepted (got %s %r)" % (status, body))
    event = poll(cid, token)
    check(isinstance(event, dict) and event.get("event") == "bucket.depleted", "... and is queued")

    sig = "sha256=" + sign(SIGNING_SECRET, raw)[len("sha256="):].upper()
    status, _ = deliver(cid, raw, {"X-Buckette-Signature": sig})
    check(status == 200, "uppercase hex is accepted (got %s)" % status)
    poll(cid, token)

    # The pre-rename name was read as a fallback until 2026-11-10 ;
    # alone, it is now no signature at all.
    status, body = deliver(cid, raw, {"X-Budgetz-Signature": sign(SIGNING_SECRET, raw)})
    check(status == 401, "the retired X-Budgetz-Signature alone is refused (got %s)" % status)
    check("X-Buckette-Signature" in str(body), "... with a refusal that names the header to send (%r)" % body)

    both = {"X-Buckette-Signature": sign(SIGNING_SECRET, raw), "X-Budgetz-Signature": "sha256=" + "0" * 64}
    status, _ = deliver(cid, raw, both)
    check(status == 200, "beside a good X-Buckette-Signature, the old header is ignored (got %s)" % status)
    poll(cid, token)

    status, _ = deliver(cid, b"not json", {"X-Buckette-Signature": sign(SIGNING_SECRET, b"not json")})
    check(status == 400, "a signed body that is not JSON is 400 (got %s)" % status)

    # The challenge: core sends it unsigned, so it is echoed unsigned.
    challenge = json.dumps({"event": "verification.challenge", "challenge": "tok-123"}).encode()
    status, body = deliver(cid, challenge, {"X-Buckette-Event": "verification.challenge"})
    check(status == 200 and body == {"challenge": "tok-123"}, "an unsigned challenge is still echoed (got %s %r)" % (status, body))
    check(poll(cid, token) is None, "... and not queued")

    # A channel without a secret: unchanged.
    status, plain = create({"ccrqKind": "buckette"})
    check(status == 200 and plain["ccrSigned"] is False, "a buckette channel without a secret has ccrSigned false")
    pcid, ptoken = plain["ccrChannelId"], plain["ccrToken"]
    status, _ = deliver(pcid, raw)
    check(status == 200, "an unsigned delivery to it is accepted, as before (got %s)" % status)
    status, _ = deliver(pcid, raw, {"X-Buckette-Signature": "sha256=00"})
    check(status == 200, "... and a signature it cannot check is ignored (got %s)" % status)
    check(isinstance(poll(pcid, ptoken), dict), "... and both are queued")

    status, legacy = create({})
    check(status == 200 and legacy["ccrSigned"] is False, "an empty body still creates a plain channel")


def main():
    if not BASE:
        print("set NOTIFIER_URL", file=sys.stderr)
        return 2
    if NO_KEY:
        main_without_key()
    else:
        main_with_key()
    if failures:
        print("\n%d check(s) failed" % len(failures))
        return 1
    print("\nall checks passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

#!/usr/bin/env python3
"""What the notifier says to a caller with no channel in hand.

- `GET /` and any path no route has answer 404 with a JSON body naming the
  service, what it does, where a channel comes from, and the website.
- The poll and live-feed routes answer a missing or wrong token with a 401
  that says how to send it and where a channel comes from.
- `no such channel` stays one answer for a malformed id and an unknown one:
  the channel id is the only thing a delivery is authorized by.

Run by hand against a running notifier on a scratch database, like the
other scripts here. Standard library only:

    NOTIFIER_URL=http://localhost:<port> python3 notifier/tests/test_wayfinding.py

NOTIFIER_ADMIN_SECRET is sent when set (to create the channel).
"""
import json
import os
import sys
import urllib.error
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
SECRET = os.environ.get("NOTIFIER_ADMIN_SECRET")

failures = []


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


def request(method, path, body=None, headers=None):
    data = json.dumps(body).encode() if body is not None else None
    req = urllib.request.Request(BASE + path, data=data, method=method, headers=headers or {})
    if data is not None:
        req.add_header("Content-Type", "application/json")
    try:
        with urllib.request.urlopen(req, timeout=10) as r:
            return r.status, dict(r.headers), r.read()
    except urllib.error.HTTPError as e:
        return e.code, dict(e.headers), e.read()


def unknown_paths():
    for path in ["/", "/help", "/docs/llm.md", "/no/such/route"]:
        status, headers, body = request("GET", path)
        check(status == 404, f"GET {path}: 404 (got {status})")
        ctype = headers.get("Content-Type", "")
        check(ctype.startswith("application/json"), f"GET {path}: JSON content type (got {ctype!r})")
        try:
            doc = json.loads(body)
        except ValueError:
            check(False, f"GET {path}: body is JSON ({body[:80]!r})")
            continue
        check(doc.get("service") == "buckette notifier", f"GET {path}: names the service")
        check(doc.get("error") == "not_found", f"GET {path}: error not_found")
        check("Console" in doc.get("message", ""), f"GET {path}: says a channel comes from the Console")
        check(doc.get("website") == "https://buckette.co/", f"GET {path}: names the website")


def channel_answers():
    headers = {"X-Notifier-Admin-Secret": SECRET} if SECRET else {}
    status, _, body = request("POST", "/channels", {}, headers)
    check(status == 200, f"POST /channels: 200 (got {status}: {body[:120]!r})")
    if status != 200:
        return
    cid = json.loads(body)["ccrChannelId"]

    for path in [f"/ch/{cid}/poll", f"/ch/{cid}/sse"]:
        for hdrs, who in [({}, "no token"), ({"Authorization": "Bearer wrong"}, "a wrong token")]:
            status, _, body = request("GET", path, headers=hdrs)
            text = body.decode(errors="replace")
            check(status == 401, f"GET {path} with {who}: 401 (got {status})")
            check(text.startswith("missing or invalid poll token"), f"GET {path} with {who}: keeps its first words")
            check("Console" in text and "https://buckette.co/" in text,
                  f"GET {path} with {who}: says where a channel comes from")

    unknown = "00000000-0000-0000-0000-000000000000"
    answers = []
    for path in [f"/ch/{unknown}/poll", "/ch/not-a-uuid/poll", f"/ch/{unknown}/sse", "/ch/not-a-uuid/sse"]:
        status, _, body = request("GET", path, headers={"Authorization": "Bearer x"})
        answers.append((status, body))
        check(status == 404 and body == b"no such channel", f"GET {path}: 404 no such channel (got {status} {body[:60]!r})")
    check(len(set(answers)) == 1, "a malformed id and an unknown one get the same answer")


if __name__ == "__main__":
    if not BASE:
        sys.exit("NOTIFIER_URL is not set")
    unknown_paths()
    channel_answers()
    print(f"\n{len(failures)} failure(s)" if failures else "\nall passed")
    sys.exit(1 if failures else 0)

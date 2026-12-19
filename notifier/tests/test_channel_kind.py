#!/usr/bin/env python3
"""The notifier's second channel kind under both of its names.

The kind was spelled "budgetz" until 2026-10-05 and is "buckette" since
(the product's rename). The notifier reads both spellings, in
a request body and in a stored row, and writes only the new one. No migration
rewrites the rows created before, so the stored-row half below is what keeps
those channels working.

The notifier has no test suite of its own, so this is run by hand against a
running notifier on a scratch database. Standard library only, plus `psql` on
PATH for the stored-row half:

    NOTIFIER_URL=http://localhost:<port> \\
    NOTIFIER_TEST_DATABASE_URL=postgres://.../notifier_test \\
      python3 notifier/tests/test_channel_kind.py

Never point NOTIFIER_TEST_DATABASE_URL at a notifier database in use: the
script rewrites the `kind` column of the channels it created. Without the
variable the stored-row half is skipped, and the script says so.
NOTIFIER_ADMIN_SECRET is sent when set.
"""
import json
import os
import subprocess
import sys
import urllib.error
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
DB = os.environ.get("NOTIFIER_TEST_DATABASE_URL")
SECRET = os.environ.get("NOTIFIER_ADMIN_SECRET")

failures = []


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


def call(method, path, body=None, headers=None):
    data = None if body is None else json.dumps(body).encode()
    hdrs = {"Content-Type": "application/json"}
    if SECRET:
        hdrs["X-Notifier-Admin-Secret"] = SECRET
    hdrs.update(headers or {})
    req = urllib.request.Request(BASE + path, data=data, method=method, headers=hdrs)
    try:
        with urllib.request.urlopen(req, timeout=10) as resp:
            raw = resp.read()
            return resp.status, (json.loads(raw) if raw else None)
    except urllib.error.HTTPError as e:
        return e.code, e.read().decode(errors="replace")


def create(kind):
    return call("POST", "/channels", {} if kind is None else {"ccrqKind": kind})


def psql(sql):
    out = subprocess.run(["psql", DB, "-At", "-v", "ON_ERROR_STOP=1", "-c", sql],
                         capture_output=True, text=True, check=True)
    return out.stdout.strip()


CHALLENGE = {"event": "verification.challenge", "challenge": "tok-123"}


def deliver(channel_id, headers=None):
    return call("POST", f"/ch/{channel_id}", CHALLENGE, headers)


def echoes(channel_id, headers=None):
    status, body = deliver(channel_id, headers)
    return status == 200 and body == {"challenge": "tok-123"}


def listed_kind(channel_id):
    status, rows = call("GET", "/admin/channels")
    assert status == 200, (status, rows)
    return next(r["cdrKind"] for r in rows if r["cdrChannelId"] == channel_id)


def main():
    if not BASE:
        sys.exit("set NOTIFIER_URL to a running notifier on a scratch database")

    # The new name.
    status, new = create("buckette")
    check(status == 200 and new["ccrKind"] == "buckette", 'a "buckette" channel is created and reported as "buckette"')
    check(echoes(new["ccrChannelId"]), 'a "buckette" channel echoes a verification challenge')
    check(echoes(new["ccrChannelId"], {"X-Buckette-Event": "verification.challenge"}),
          "... and with the event header as well as the body field")

    # The old name in a request: still read, and written back as the new one.
    status, old = create("budgetz")
    check(status == 200, 'a "budgetz" channel is still created (the pre-rename name in a request)')
    check(status == 200 and old["ccrKind"] == "buckette", '... and is reported as "buckette"')
    check(status == 200 and echoes(old["ccrChannelId"]), "... and echoes a verification challenge")
    check(status == 200 and listed_kind(old["ccrChannelId"]) == "buckette", '... and is listed as "buckette"')

    # Neither name.
    status, none = create(None)
    check(status == 200 and none["ccrKind"] == "none", 'no kind is still "none"')
    s, body = deliver(none["ccrChannelId"])
    check(s == 200 and body == {}, 'a "none" channel queues the challenge instead of echoing it')
    status, _ = create("github")
    check(status == 400, "an unknown kind is refused with a 400")
    status, _ = create("Budgetz")
    check(status == 400, "the names are case-sensitive, as before")

    if not DB:
        print("skip the stored-row half: NOTIFIER_TEST_DATABASE_URL is not set")
    else:
        check(psql(f"SELECT kind FROM channels WHERE id = '{new['ccrChannelId']}'") == "buckette",
              'a new channel\'s row stores "buckette"')
        check(psql(f"SELECT kind FROM channels WHERE id = '{old['ccrChannelId']}'") == "buckette",
              'so does one created under the old name')
        # A row as a notifier built before the rename wrote it.
        cid = old["ccrChannelId"]
        psql(f"UPDATE channels SET kind = 'budgetz' WHERE id = '{cid}'")
        check(echoes(cid), 'a row that stores "budgetz" still echoes a verification challenge')
        check(listed_kind(cid) == "buckette", '... and is listed as "buckette"')
        check(psql(f"SELECT kind FROM channels WHERE id = '{cid}'") == "budgetz",
              "... and reading it does not rewrite the row")

    for ch in (new, old, none):
        if isinstance(ch, dict):
            call("DELETE", f"/admin/channels/{ch['ccrChannelId']}")

    if failures:
        sys.exit(f"{len(failures)} failed")
    print("all passed")


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""An event delivered just after an SSE listener left is not lost.

The stream used to take the oldest event off the channel and then write it
to the socket. A client that has closed its end is only noticed when a
write fails, and the first write after the close still succeeds (into the
kernel's buffer; the peer answers it with a reset). So the first event
delivered after a listener went away was deleted, written into a dead
connection, and never shown to anyone (found in a user walkthrough, with the
Console's Disconnect button).

Since the fix a stream claims the events it writes and deletes them only
once later writes on the same connection have gone through; a failed write
puts them back. This script checks, against a running notifier:

1. close a stream, deliver, reconnect: the event arrives (the bug);
2. a live stream gets an event, and after it is confirmed a new stream does
   not get it again (no duplicate in the ordinary case);
3. with no listener, 205 deliveries leave the newest 200, which a stream
   hands out oldest first (the channel's bound and order still hold).

Standard library only; run by hand against a running notifier on a scratch
database (see test_channel_kind.py):

    NOTIFIER_URL=http://localhost:<port> python3 notifier/tests/test_sse_disconnect.py

NOTIFIER_ADMIN_SECRET is sent when set.
"""
import json
import os
import socket
import sys
import time
import urllib.parse
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
SECRET = os.environ.get("NOTIFIER_ADMIN_SECRET")
FAILURES = []


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        FAILURES.append(what)


def create_channel():
    hdrs = {"Content-Type": "application/json"}
    if SECRET:
        hdrs["X-Notifier-Admin-Secret"] = SECRET
    req = urllib.request.Request(BASE + "/channels", data=b"{}", method="POST", headers=hdrs)
    ch = json.load(urllib.request.urlopen(req, timeout=10))
    return ch["ccrChannelId"], ch["ccrToken"]


def deliver(cid, payload):
    req = urllib.request.Request(
        f"{BASE}/ch/{cid}", data=json.dumps(payload).encode(), method="POST",
        headers={"Content-Type": "application/json"})
    urllib.request.urlopen(req, timeout=10).read()


class Stream:
    """A raw SSE connection, read frame by frame (chunked encoding is
    stripped crudely: only `data:` lines of unnamed events are kept)."""

    def __init__(self, cid, token):
        u = urllib.parse.urlparse(BASE)
        self.sock = socket.create_connection((u.hostname, u.port), timeout=5)
        self.sock.sendall((f"GET /ch/{cid}/sse?token={token} HTTP/1.1\r\n"
                           f"Host: {u.netloc}\r\nAccept: text/event-stream\r\n\r\n").encode())
        self.buf = b""
        self.headers_done = False

    def events(self, seconds):
        """The JSON payloads of the unnamed events read within `seconds`."""
        out = []
        deadline = time.monotonic() + seconds
        while time.monotonic() < deadline:
            self.sock.settimeout(max(0.05, deadline - time.monotonic()))
            try:
                chunk = self.sock.recv(65536)
            except socket.timeout:
                break
            if not chunk:
                break
            self.buf += chunk
            out.extend(self._frames())
        return out

    def _frames(self):
        if not self.headers_done:
            if b"\r\n\r\n" not in self.buf:
                return []
            self.buf = self.buf.split(b"\r\n\r\n", 1)[1]
            self.headers_done = True
        # Only complete lines are read; the rest waits for the next recv, so
        # a frame is counted once.
        cut = self.buf.rfind(b"\n")
        if cut < 0:
            return []
        complete, self.buf = self.buf[:cut + 1], self.buf[cut + 1:]
        found = []
        for line in complete.decode(errors="replace").splitlines():
            if line.startswith("data:") and line[5:].strip() not in ("", "{}"):
                try:
                    found.append(json.loads(line[5:].strip()))
                except ValueError:
                    pass
        return found

    def close(self):
        self.sock.close()


def main():
    if not BASE:
        sys.exit("set NOTIFIER_URL to a running notifier on a scratch database")

    # 1. The bug: the listener closes, an event arrives, the next listener
    #    must get it. Several rounds, because the loss depended on where the
    #    old stream's 500 ms poll fell.
    cid, token = create_channel()
    got_all = True
    for i in range(5):
        s = Stream(cid, token)
        s.events(0.7)  # the first keepalive: the stream is open
        s.close()
        time.sleep(0.05 + 0.1 * i)
        deliver(cid, {"event": "after.disconnect", "round": i})
        time.sleep(1.5)  # long enough for the old stream to have drained it
        again = Stream(cid, token)
        got = again.events(3)
        again.close()
        ok = any(e.get("round") == i for e in got)
        got_all = got_all and ok
        print(f"     round {i}: reconnect read {got}")
    check(got_all, "an event delivered after a listener closed reaches the next listener")

    # 2. The ordinary case: a live listener gets it once.
    cid, token = create_channel()
    s = Stream(cid, token)
    s.events(0.7)
    deliver(cid, {"event": "live", "n": 1})
    got = s.events(3)
    check([e.get("n") for e in got] == [1], f"a live listener gets the event once ({got})")
    s.close()
    again = Stream(cid, token)
    got = again.events(2)
    again.close()
    check(got == [], f"a confirmed event is not handed out again ({got})")

    # 3. The bound and the order.
    cid, token = create_channel()
    for n in range(205):
        deliver(cid, {"event": "bulk", "n": n})
    s = Stream(cid, token)
    got = s.events(6)
    s.close()
    ns = [e.get("n") for e in got]
    check(ns == list(range(5, 205)), f"205 deliveries leave the newest 200, oldest first (got {len(ns)}: {ns[:3]}..{ns[-3:]})")

    sys.exit(1 if FAILURES else 0)


main()

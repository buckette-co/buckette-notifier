#!/usr/bin/env python3
"""The live feed's first frame is a keepalive a browser EventSource can see.

A named SSE event with no data line is never dispatched (the specification
drops an event whose data buffer is empty), so the Console's `keepalive`
listener never fired and the feed read "Connecting" until the first real
notification. This reads the raw stream and checks the frame carries a
`data:` line. Standard library only; run by hand against a running notifier
(see test_channel_kind.py):

    NOTIFIER_URL=http://localhost:<port> python3 notifier/tests/test_sse_keepalive.py
"""
import json
import os
import socket
import sys
import urllib.parse
import urllib.request

BASE = os.environ.get("NOTIFIER_URL", "").rstrip("/")
SECRET = os.environ.get("NOTIFIER_ADMIN_SECRET")


def main():
    if not BASE:
        sys.exit("set NOTIFIER_URL to a running notifier on a scratch database")
    hdrs = {"Content-Type": "application/json"}
    if SECRET:
        hdrs["X-Notifier-Admin-Secret"] = SECRET
    req = urllib.request.Request(BASE + "/channels", data=b"{}", method="POST", headers=hdrs)
    ch = json.load(urllib.request.urlopen(req, timeout=10))
    u = urllib.parse.urlparse(BASE)
    s = socket.create_connection((u.hostname, u.port), timeout=5)
    s.sendall((f"GET /ch/{ch['ccrChannelId']}/sse?token={ch['ccrToken']} HTTP/1.1\r\n"
               f"Host: {u.netloc}\r\nAccept: text/event-stream\r\n\r\n").encode())
    buf = b""
    while b"\n\n" not in buf.split(b"\r\n\r\n", 1)[-1]:
        chunk = s.recv(4096)
        if not chunk:
            break
        buf += chunk
    s.close()
    frame = buf.split(b"\r\n\r\n", 1)[-1].decode()
    ok = "event:keepalive" in frame.replace("event: ", "event:") and "data:" in frame
    print(("ok   " if ok else "FAIL ") + "the first frame is a keepalive event with a data line: " + repr(frame))
    sys.exit(0 if ok else 1)


main()

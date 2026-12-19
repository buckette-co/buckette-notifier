#!/usr/bin/env python3
"""Forwarder templates: a Tramaj template per forwarder, evaluated by the notifier.

Runs one fake standing in for Slack, Discord and PagerDuty on localhost and
checks what reaches it: the save check (400s naming the sample), a
template's message on each target with the notifier's envelope and escaping
kept (no mention, no markup, no link of the template's own outside the
filter), the fallback to the built-in message with the error recorded on
the forwarder, the "Open in buckette" link from the forwarder's
`buckette/console-url` metadata, clearing a template, the test route and
the preview route.

Like the other scripts here, run by hand against a running notifier on a
scratch database, standard library only. The notifier needs
NOTIFIER_ADMIN_SECRET, NOTIFIER_SECRETS_MASTER_KEY, and all three origins
pointing at the fake this script starts:

    NOTIFIER_FORWARD_SLACK_ORIGIN=http://127.0.0.1:<fake-port> \\
    NOTIFIER_FORWARD_DISCORD_ORIGIN=http://127.0.0.1:<fake-port> \\
    NOTIFIER_FORWARD_PAGERDUTY_ORIGIN=http://127.0.0.1:<fake-port> notifier &
    NOTIFIER_URL=http://localhost:<port> NOTIFIER_ADMIN_SECRET=... \\
      FAKE_TARGETS_PORT=<fake-port> python3 notifier/tests/test_forwarder_templates.py

It takes a few seconds.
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
FAKE_PORT = int(os.environ.get("FAKE_TARGETS_PORT", "0"))

SIGNING_SECRET = "whsec-forwarder-templates-0123456789"
SLACK = "https://hooks.slack.com/services/T000/B000/"
DISCORD = "https://discord.com/api/webhooks/123456789012345678/"
TENANT = "11111111-1111-1111-1111-111111111111"
BUCKET = "22222222-2222-2222-2222-222222222222"
CONSOLE = "https://console.buckette.example"
BUCKET_URL = CONSOLE + "/console/" + TENANT + "/bucket/" + BUCKET

WORKED = """@console = import("buckette/console", {"console": $ctx.console, "event": $ctx.event})
@d = $ctx.event.details
{
  "title": "Low on " <> $d.dimension <> ": " <> branch($ctx.bucket.title, eq($ctx.bucket.title, null), $ctx.bucket.id),
  "text": format-number(real($d.amount), 0, ",") <> " left",
  "links": branch([{"label": "Open in buckette", "url": $console.vals.bucket-url}], eq($console.vals.bucket-url, null), [])
}
"""

# Strings that would ping or format if they reached the target as markup.
HOSTILE = """{
  "title": "@everyone <!channel> " <> $ctx.event.event,
  "summary": "<!here> preview",
  "text": "hi <@U123> @everyone **bold** [x](https://evil.example)",
  "fields": [{"name": "<!channel>", "value": "@here"}],
  "links": [{"label": "<!channel>", "url": "https://example.com/a(b)"}, {"label": "bad", "url": "javascript:alert(1)"}]
}
"""

failures = []
received = {}  # name (last path segment, or routing key) -> bodies
lock = threading.Lock()


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


class Fake(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_POST(self):
        n = int(self.headers.get("Content-Length", "0"))
        body = json.loads(self.rfile.read(n) or b"null")
        if self.path == "/v2/enqueue":
            name = body.get("routing_key", "<none>")
            code, out = 202, json.dumps({"status": "success"}).encode()
        else:
            name = self.path.rsplit("/", 1)[-1]
            code, out = (204, b"") if self.path.startswith("/api/webhooks/") else (200, b"ok")
        with lock:
            received.setdefault(name, []).append(body)
        self.send_response(code)
        self.send_header("Content-Length", str(len(out)))
        self.end_headers()
        self.wfile.write(out)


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


def deliver(cid, event, details=None, metadata=None):
    env = {
        "event": event,
        "tenant_id": TENANT,
        "bucket_id": BUCKET,
        "timestamp": "2026-10-22T10:00:00Z",
        "details": details or {"dimension": "tokens", "level": "critical", "amount": 12.5, "fraction": 4.5},
        "bucket_metadata": metadata if metadata is not None else {"buckette/bucket-title": "Crawl <!channel> @everyone"},
        "webhook_metadata": {"buckette/hosted-notifier": {"notifier_channel_id": cid}},
    }
    raw = json.dumps(env).encode()
    sig = "sha256=" + hmac.new(SIGNING_SECRET.encode(), raw, hashlib.sha256).hexdigest()
    return request("POST", "/ch/" + cid, raw, {"X-Buckette-Signature": sig}, admin=False)


def fwd_path(cid, fid=None, tail=""):
    return "/admin/channels/%s/forwarders" % cid + ("/" + fid if fid else "") + tail


def create(cid, target, secret, events=None, template=None, metadata=None, label="#ops"):
    body = {"cfrqTarget": target, "cfrqLabel": label, "cfrqSecret": secret}
    if events is not None:
        body["cfrqEvents"] = events
    if template is not None:
        body["cfrqTemplate"] = template
    if metadata is not None:
        body["cfrqMetadata"] = metadata
    return request("POST", fwd_path(cid), body)


def get_fwd(cid, fid):
    status, rows = request("GET", fwd_path(cid))
    return next((r for r in rows if r["frId"] == fid), None) if status == 200 else None


def pd_key(prefix):
    return (prefix + "0" * 32)[:32]


def blocks_text(m):
    return json.dumps(m.get("blocks", []))


def save_checks(cid):
    meta = {"buckette/console-url": CONSOLE}
    status, body = create(cid, "slack", SLACK + "x", template='{"title": ')
    check(status == 400 and "not saved" in str(body), "a template that does not parse is 400 (%s %s)" % (status, str(body)[:120]))
    status, body = create(cid, "slack", SLACK + "x", template='{"titel": "typo"}')
    check(status == 400 and "bucket.low_balance" in str(body) and "unknown key" in str(body),
          "an unknown key is 400 naming the sample (%s %s)" % (status, str(body)[:160]))
    status, body = create(cid, "slack", SLACK + "x", events=["bucket.critical_balance", "bucket.replenish_discarded"],
                          template='{"title": "x", "text": $ctx.event.details.dimension}')
    check(status == 400 and "bucket.replenish_discarded" in str(body),
          "a template failing on one sample names that sample (%s %s)" % (status, str(body)[:160]))
    status, body = create(cid, "slack", SLACK + "x", template="x" * 17000)
    check(status == 400 and "bytes" in str(body), "a template over 16 KiB is 400 (%s)" % status)
    status, body = create(cid, "slack", SLACK + "x", metadata={"buckette/other": "x"})
    check(status == 400 and "unknown forwarder metadata key" in str(body), "an unknown metadata key is 400 (%s)" % status)
    status, body = create(cid, "slack", SLACK + "x", metadata={"buckette/console-url": 42})
    check(status == 400, "a console URL that is not a string is 400 (%s)" % status)
    status, body = create(cid, "slack", SLACK + "x", metadata="nope")
    check(status == 400, "metadata that is not an object is 400 (%s)" % status)
    status, rows = request("GET", fwd_path(cid))
    check(status == 200 and rows == [], "nothing refused was stored (%r)" % rows)

    status, ok = create(cid, "slack", SLACK + "worked", template=WORKED, metadata=meta,
                        events=["bucket.low_balance", "bucket.critical_balance"])
    check(status == 200 and ok["frTemplate"] == WORKED and ok["frTemplateSetAt"] and ok["frTemplateFailures"] == 0
          and ok["frTemplateError"] is None,
          "a valid template is stored and returned (%s %r)" % (status, ok if status != 200 else ""))
    check("metadata" not in json.dumps(ok).lower(), "... and the metadata is not returned")
    return ok


def slack_checks(cid, worked):
    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got("worked")) >= 1, 10), "a templated message reaches Slack")
    m = got("worked")[0] if got("worked") else {}
    blocks = m.get("blocks", [])
    header = next((b for b in blocks if b.get("type") == "header"), {})
    title = header.get("text", {}).get("text", "")
    check(title.startswith("Low on tokens: Crawl &lt;!channel&gt;"), "... the template's title, the tenant's title escaped (%r)" % title)
    check("<!channel>" not in json.dumps(m), "... and no <!channel> anywhere in the body")
    check(m.get("text", "").startswith("Low on tokens"), "... the preview line falls back to the title (%r)" % m.get("text"))
    check("13 left" in blocks_text(m), "... real() and format-number on a fractional amount (%s)" % blocks_text(m)[:200])
    check("<%s|Open in buckette>" % BUCKET_URL in blocks_text(m), "... the Console link from the forwarder's metadata")
    row = get_fwd(cid, worked["frId"])
    check(row["frTemplateFailures"] == 0 and row["frTemplateError"] is None and row["frLastError"] is None,
          "... and nothing recorded on the forwarder")

    # Hostile strings in a template: escaped, the bad link dropped with a warning.
    status, hostile = create(cid, "slack", SLACK + "hostile", template=HOSTILE, events=["bucket.depleted"])
    check(status == 200, "a template with mentions in its strings is accepted (%s %s)" % (status, str(hostile)[:200]))
    deliver(cid, "bucket.depleted")
    check(wait_for(lambda: len(got("hostile")) >= 1, 10), "... its message reaches Slack")
    h = json.dumps(got("hostile")[0] if got("hostile") else {})
    check(all(s not in h for s in ["<!channel>", "<!here>", "<@U123>", "javascript:"]),
          "... with no mention and no unfiltered link: %s" % h[:300])
    check("<https://example.com/a(b)|&lt;!channel&gt;>" in h, "... the kept link, its label escaped")
    row = get_fwd(cid, hostile["frId"])
    check(row["frTemplateFailures"] == 0 and "dropped" in (row["frTemplateError"] or ""),
          "... the dropped link is a warning on the forwarder, not a failure (%r)" % row["frTemplateError"])

    # A template that works on every sample but fails on this event: a
    # reserved key in the tenant's own bucket metadata. The built-in message
    # is sent, the failure is recorded, the target's failures are not touched.
    deliver(cid, "bucket.low_balance", {"dimension": "tokens", "level": "low", "amount": 30, "fraction": 20},
            metadata={"$sym": "boom", "buckette/bucket-title": "Poisoned"})
    check(wait_for(lambda: len(got("worked")) >= 2, 10), "a failing template still sends a message")
    m = got("worked")[1] if len(got("worked")) >= 2 else {}
    check("Low balance" in m.get("text", "") and "Poisoned" in m.get("text", ""),
          "... the built-in one (%r)" % m.get("text"))
    check("<%s|Open in buckette>" % BUCKET_URL in blocks_text(m), "... with the Console link the built-in message gains")
    row = get_fwd(cid, worked["frId"])
    check(row["frTemplateFailures"] == 1 and row["frTemplateError"] and row["frTemplateErrorAt"],
          "... and the failure is recorded (%r, %r)" % (row["frTemplateFailures"], row["frTemplateError"]))
    check(row["frLastError"] is None and row["frEnabled"], "... without counting against the target")

    # Widening the events re-runs the check; narrowing does not refuse.
    status, body = request("PATCH", fwd_path(cid, worked["frId"]), {"ufrqEvents": ["bucket.low_balance", "bucket.replenish_discarded"]})
    check(status == 400 and "bucket.replenish_discarded" in str(body), "widening the events to one the template fails on is 400 (%s)" % status)
    status, body = request("PATCH", fwd_path(cid, worked["frId"]), {"ufrqEvents": ["bucket.critical_balance"]})
    check(status == 200, "narrowing them is accepted (%s)" % status)

    # The test route: the first effective event's sample, through the template.
    status, body = request("POST", fwd_path(cid, worked["frId"], "/test"))
    check(status == 200 and body["tfrOk"], "the test route sends (%s %r)" % (status, body))
    t = got("worked")[-1] if got("worked") else {}
    check("Low on tokens: Nightly crawl" in json.dumps(t), "... the template on the sample (%s)" % json.dumps(t)[:200])

    # Clearing a template: back to the built-in message, the record reset.
    status, body = request("PATCH", fwd_path(cid, worked["frId"]), {"ufrqTemplate": ""})
    check(status == 200 and body["frTemplate"] is None and body["frTemplateFailures"] == 0 and body["frTemplateError"] is None,
          "clearing the template resets its record (%s %r)" % (status, body if status != 200 else ""))
    before = len(got("worked"))
    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got("worked")) > before, 10) and "Critical balance" in got("worked")[-1].get("text", ""),
          "... and the built-in message is sent")
    status, body = request("PATCH", fwd_path(cid, worked["frId"]), {"ufrqTemplate": WORKED, "ufrqMetadata": {}})
    check(status == 200 and body["frTemplate"] == WORKED, "a template can be set again by PATCH (%s)" % status)
    before = len(got("worked"))
    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got("worked")) > before, 10) and "console" not in blocks_text(got("worked")[-1]),
          "... and with the metadata emptied, no Console link")


def discord_checks(cid):
    status, d = create(cid, "discord", DISCORD + "dtok", template=HOSTILE, events=["bucket.overage"],
                       metadata={"buckette/console-url": CONSOLE})
    check(status == 200, "a Discord forwarder with a template (%s %s)" % (status, str(d)[:200]))
    deliver(cid, "bucket.overage")
    check(wait_for(lambda: len(got("dtok")) >= 1, 10), "its message reaches Discord")
    m = got("dtok")[0] if got("dtok") else {}
    check(m.get("allowed_mentions") == {"parse": []}, "... with no mention allowed to ping")
    e = (m.get("embeds") or [{}])[0]
    check(e.get("title", "").startswith("\\@everyone \\<!channel\\>"), "... the title escaped (%r)" % e.get("title"))
    desc = e.get("description", "")
    check("\\@everyone" in desc and "\\*\\*bold\\*\\*" in desc and "\\[x\\]\\(https\\:" in desc,
          "... the text escaped, its markdown link inert (%r)" % desc)
    check("[\\<!channel\\>](https://example.com/a%28b%29)" in desc and e.get("url") == "https://example.com/a(b)",
          "... the kept link appended and as the embed url (%r)" % e.get("url"))
    check("javascript" not in json.dumps(m), "... the bad link dropped")
    check(e.get("color") == 0x9B59B6 and TENANT in e.get("footer", {}).get("text", ""),
          "... the colour and footer are the notifier's")

    status, b = create(cid, "discord", DISCORD + "builtin", events=["bucket.depleted"],
                       metadata={"buckette/console-url": CONSOLE + "/"})
    deliver(cid, "bucket.depleted")
    check(wait_for(lambda: len(got("builtin")) >= 1, 10), "a built-in Discord message")
    e = (got("builtin")[0].get("embeds") or [{}])[0] if got("builtin") else {}
    check(e.get("url") == BUCKET_URL and "[Open in buckette](%s)" % BUCKET_URL in e.get("description", ""),
          "... gains the Console link (trailing / dropped) (%r)" % e.get("url"))


def pagerduty_checks(cid):
    key = pd_key("tpl")
    template = '{"summary": "custom " <> $ctx.event.event, "text": "body", "fields": [{"name": "severity", "value": "info"}], "links": [{"label": "runbook", "url": "https://runbook.example/x"}]}'
    status, p = create(cid, "pagerduty", key, template=template, metadata={"buckette/console-url": CONSOLE})
    check(status == 200, "a PagerDuty forwarder with a template (%s %s)" % (status, str(p)[:200]))
    deliver(cid, "bucket.critical_balance")
    check(wait_for(lambda: len(got(key)) >= 1, 10), "its trigger reaches PagerDuty")
    m = got(key)[0] if got(key) else {}
    pl = m.get("payload", {})
    check(m.get("event_action") == "trigger" and m.get("dedup_key") == "buckette:%s:%s:tokens" % (TENANT, BUCKET),
          "... the action and dedup key are the notifier's")
    check(pl.get("severity") == "error" and pl.get("summary") == "custom bucket.critical_balance",
          "... the severity too, the summary the template's (%r)" % pl.get("summary"))
    cd = pl.get("custom_details", {})
    check(cd.get("message") == "body" and cd.get("fields") == {"severity": "info"} and cd.get("event", {}).get("event") == "bucket.critical_balance",
          "... custom_details carry the message, fields and envelope")
    check("webhook_metadata" in cd.get("event", {}), "... the envelope as delivered, as today")
    check(m.get("links") == [{"href": "https://runbook.example/x", "text": "runbook"}], "... the template's links")
    check(m.get("routing_key") == key, "... the routing key added at send time")
    deliver(cid, "bucket.balance_recovered", {"dimension": "tokens", "level": "normal", "amount": 80, "fraction": 80, "previous_level": "critical"})
    check(wait_for(lambda: len(got(key)) >= 2, 10), "a recovery reaches PagerDuty")
    r = got(key)[1] if len(got(key)) >= 2 else {}
    check(r.get("event_action") == "resolve" and set(r) == {"event_action", "dedup_key", "routing_key"},
          "... as the built-in resolve, not templated (%r)" % sorted(r))
    status, body = request("POST", fwd_path(cid, p["frId"], "/test"))
    check(status == 200 and body["tfrOk"], "PagerDuty's test is still an info trigger and its resolve (%s %r)" % (status, body))
    last = got(key)[-2:] if len(got(key)) >= 4 else [{}, {}]
    check(last[0].get("payload", {}).get("severity") == "info" and last[1].get("event_action") == "resolve",
          "... as before")

    key2 = pd_key("builtin")
    create(cid, "pagerduty", key2, metadata={"buckette/console-url": CONSOLE})
    deliver(cid, "bucket.depleted")
    check(wait_for(lambda: len(got(key2)) >= 1, 10), "a built-in PagerDuty trigger")
    m = got(key2)[0] if got(key2) else {}
    check(m.get("links") == [{"href": BUCKET_URL, "text": "Open in buckette"}], "... gains the Console link (%r)" % m.get("links"))


def preview_checks():
    body = {"target": "slack", "template": WORKED, "event": "bucket.low_balance", "consoleUrl": CONSOLE}
    status, p = request("POST", "/admin/forwarders/preview", body)
    check(status == 200 and p["ok"] and p["error"] is None, "the preview evaluates a template (%s %r)" % (status, p))
    check(p and p["contents"]["contents"]["title"] == "Low on tokens: Nightly crawl" and "13 left" in json.dumps(p["body"]),
          "... and returns the contents and the body")
    check(p and CONSOLE + "/console/" in json.dumps(p["body"]), "... with the Console link from consoleUrl")
    status, p = request("POST", "/admin/forwarders/preview", dict(body, target="pagerduty", event="bucket.critical_balance"))
    check(status == 200 and p["body"]["routing_key"] == "<routing key>", "... a PagerDuty body with a placeholder credential")
    status, p = request("POST", "/admin/forwarders/preview", dict(body, template='{"titel": 1}'))
    check(status == 200 and not p["ok"] and "unknown key" in p["error"] and p["contents"] is None and p["body"],
          "a failing template previews the fallback with the error (%s %r)" % (status, p))
    status, p = request("POST", "/admin/forwarders/preview", dict(body, template=None))
    check(status == 200 and p["ok"] and p["contents"] is None and "Low balance" in json.dumps(p["body"]),
          "no template previews the built-in message")
    status, p = request("POST", "/admin/forwarders/preview", dict(body, event="bucket.unheard_of"))
    check(status == 400, "an event without a sample is 400 (%s)" % status)
    status, p = request("POST", "/admin/forwarders/preview", dict(body, consoleUrl="http://evil.example"))
    check(status == 400, "a console URL that is not https is 400 (%s)" % status)
    status, p = request("POST", "/admin/forwarders/preview", body, admin=False)
    check(status == 403, "the preview needs the admin secret (%s)" % status)


def main():
    if not BASE or not ADMIN or not FAKE_PORT:
        print("set NOTIFIER_URL, NOTIFIER_ADMIN_SECRET and FAKE_TARGETS_PORT", file=sys.stderr)
        return 2
    server = http.server.ThreadingHTTPServer(("127.0.0.1", FAKE_PORT), Fake)
    threading.Thread(target=server.serve_forever, daemon=True).start()

    cids = []
    for _ in range(3):
        status, signed = request("POST", "/channels", {"ccrqKind": "buckette", "ccrqSecret": SIGNING_SECRET})
        assert status == 200, signed
        cids.append(signed["ccrChannelId"])

    worked = save_checks(cids[0])
    slack_checks(cids[0], worked)
    discord_checks(cids[1])
    pagerduty_checks(cids[2])
    preview_checks()

    server.shutdown()
    if failures:
        print("\n%d check(s) failed" % len(failures))
        return 1
    print("\nall checks passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

"""Drive the hindsight-banks provisioner against a stub of the Hindsight v1.1.0 API."""

import copy
import json
import subprocess
import sys
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import parse_qs, unquote, urlsplit

SCRIPT, BANKS_JSON = sys.argv[1], sys.argv[2]
API_KEY = "stub-key"
PAGE_CAP = 2

AUTOMATIC = [
    ("default", "after-consolidation", {"mode": "delta", "refresh_after_consolidation": True}),
    ("default", "cron", {"refresh_cron": "0 3 * * *"}),
    ("team notes", "full-cron", {"full_refresh_cron": "0 3 * * 0"}),
]
MANUAL = [
    ("default", "manual", {"refresh_after_consolidation": False, "refresh_cron": None}),
    ("default", "no-trigger", None),
    ("team notes", "manual-too", {"mode": "full"}),
]


class Stub:
    def __init__(self):
        self.overrides = {"default": {}, "team notes": {}}
        self.models = {"default": {}, "team notes": {}}
        for bank, model, trigger in AUTOMATIC + MANUAL:
            self.models[bank][model] = copy.deepcopy(trigger)
        self.log = []
        self.fail_path = None


stub = Stub()


def page(items, query):
    limit = min(int(query["limit"][0]), PAGE_CAP)
    offset = int(query["offset"][0])
    return items[offset : offset + limit], len(items)


class Handler(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def reply(self, status, body):
        data = json.dumps(body).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def handle_any(self, method):
        url = urlsplit(self.path)
        parts = [unquote(p) for p in url.path.strip("/").split("/")]
        query = parse_qs(url.query)
        stub.log.append((method, parts))
        if self.headers.get("Authorization") != f"Bearer {API_KEY}":
            return self.reply(401, {"detail": "invalid API key"})
        if url.path == stub.fail_path:
            return self.reply(500, {"detail": "boom"})
        length = int(self.headers.get("Content-Length") or 0)
        body = json.loads(self.rfile.read(length)) if length else None

        match method, parts:
            case "GET", ["v1", "default", "banks"]:
                items, total = page(sorted(stub.overrides), query)
                return self.reply(200, {"banks": [{"bank_id": b} for b in items], "total": total})
            case "PATCH", ["v1", "default", "banks", bank, "config"]:
                stub.overrides.setdefault(bank, {}).update(body["updates"])
                stub.models.setdefault(bank, {})
                return self.reply(200, {"bank_id": bank, "overrides": stub.overrides[bank]})
            case "GET", ["v1", "default", "banks", bank, "mental-models"]:
                with_trigger = query.get("detail") in (["content"], ["full"])
                items, total = page(sorted(stub.models[bank].items()), query)
                rendered = [
                    {"id": model, **({"trigger": trigger} if with_trigger else {})}
                    for model, trigger in items
                ]
                return self.reply(200, {"items": rendered, "total": total})
            case "PATCH", ["v1", "default", "banks", bank, "mental-models", model]:
                current = stub.models[bank][model] or {}
                stub.models[bank][model] = {**current, **body["trigger"]}
                return self.reply(200, {"id": model, "trigger": stub.models[bank][model]})
        return self.reply(404, {"detail": "not found"})

    def do_GET(self):
        self.handle_any("GET")

    def do_PATCH(self):
        self.handle_any("PATCH")


server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
threading.Thread(target=server.serve_forever, daemon=True).start()
api_url = f"http://127.0.0.1:{server.server_address[1]}/"
work = Path(tempfile.mkdtemp())
good_key = work / "good-key"
good_key.write_text(API_KEY + "\n")
bad_key = work / "bad-key"
bad_key.write_text("wrong\n")


def run(key_file):
    stub.log.clear()
    result = subprocess.run(
        [SCRIPT, api_url, str(key_file), BANKS_JSON], capture_output=True, text=True
    )
    output = result.stdout + result.stderr
    assert API_KEY not in output, "the API key leaked into the output"
    return result


def is_automatic(trigger):
    trigger = trigger or {}
    return bool(
        trigger.get("refresh_after_consolidation")
        or trigger.get("refresh_cron")
        or trigger.get("full_refresh_cron")
    )


declared = json.loads(Path(BANKS_JSON).read_text())

first = run(good_key)
assert first.returncode == 0, first.stderr
for bank, config in declared.items():
    assert stub.overrides[bank] == config, (bank, stub.overrides[bank])
for bank, models in stub.models.items():
    for model, trigger in models.items():
        assert not is_automatic(trigger), (bank, model, trigger)
assert stub.models["default"]["after-consolidation"]["mode"] == "delta"
assert stub.models["default"]["no-trigger"] is None
patched = {
    (parts[3], parts[5])
    for method, parts in stub.log
    if method == "PATCH" and "mental-models" in parts
}
assert patched == {(bank, model) for bank, model, _ in AUTOMATIC}, patched

state = (copy.deepcopy(stub.overrides), copy.deepcopy(stub.models))
second = run(good_key)
assert second.returncode == 0, second.stderr
assert (stub.overrides, stub.models) == state, "a second run changed server state"
assert not any(m == "PATCH" and "mental-models" in p for m, p in stub.log), stub.log

stub.models["team notes"]["back-to-auto"] = {"refresh_after_consolidation": True}
stub.fail_path = "/v1/default/banks/team%20notes/mental-models"
failed = run(good_key)
assert failed.returncode != 0, "a 500 response must fail the run"
assert "HTTP 500" in failed.stderr, failed.stderr
assert stub.models["team notes"]["back-to-auto"]["refresh_after_consolidation"]
stub.fail_path = None

rejected = run(bad_key)
assert rejected.returncode != 0, "a rejected key must fail the run"
assert "HTTP 401" in rejected.stderr, rejected.stderr

print("hindsight-banks: all checks passed")

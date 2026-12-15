"""Drive the hindsight-banks provisioner against a stub of the Hindsight v1.3.0 API."""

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

AFTER_CONSOLIDATION = {"refresh_after_consolidation": True, "refresh_cron": None}
OTHER_SETTINGS = {"mode": "delta", "fact_types": ["observation"], "full_refresh_cron": "0 3 * * 0"}


class Stub:
    def __init__(self):
        self.models = {
            "main": {
                "user-profile": {"name": "Work profile", "trigger": {"refresh_after_consolidation": True}},
                "cron": {"trigger": {**OTHER_SETTINGS, "refresh_cron": "0 3 * * *"}},
                "manual": {"trigger": {"refresh_after_consolidation": False}},
            },
            "mycroft-casey": {
                "no-trigger": {"trigger": None},
                "user-profile": {
                    "name": "Old profile",
                    "source_query": "Old query",
                    "max_tokens": 512,
                    "content": "Existing summary",
                    "trigger": {**OTHER_SETTINGS, **AFTER_CONSOLIDATION},
                },
            },
            "team notes": {"auto": {"trigger": {"refresh_after_consolidation": True}}},
            "no policy": {"manual": {"trigger": {"refresh_after_consolidation": False}}},
            "unknown": {"auto": {"trigger": {"refresh_after_consolidation": True}}},
        }
        self.directives = {
            "mycroft-casey": {
                "other": {"name": "Other", "content": "Keep me", "is_active": True},
                "existing": {
                    "name": "Act on what you remember",
                    "content": "Old rule",
                    "priority": 1,
                    "is_active": False,
                },
            },
        }
        self.overrides = {bank: {} for bank in self.models}
        self.log = []
        self.fail_path: str | None = None


stub = Stub()


def page(items, query):
    limit = min(int(query["limit"][0]), PAGE_CAP)
    offset = int(query["offset"][0])
    return items[offset : offset + limit], len(items)


class Handler(BaseHTTPRequestHandler):
    def log_message(self, format, *args):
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
        body = json.loads(self.rfile.read(length)) if length else {}

        match method, parts:
            case "PATCH", ["v1", "default", "banks", bank, "config"]:
                stub.overrides.setdefault(bank, {}).update(body["updates"])
                stub.models.setdefault(bank, {})
                stub.directives.setdefault(bank, {})
                return self.reply(200, {"bank_id": bank, "overrides": stub.overrides[bank]})
            case "GET", ["v1", "default", "banks", bank, "mental-models"]:
                detailed = query.get("detail") in (["content"], ["full"])
                items, total = page(sorted(stub.models[bank].items()), query)
                rendered = [{"id": k, **(v if detailed else {})} for k, v in items]
                return self.reply(200, {"items": rendered, "total": total})
            case "POST", ["v1", "default", "banks", bank, "mental-models"]:
                model = body.pop("id")
                if model in stub.models[bank]:
                    return self.reply(409, {"detail": "duplicate model"})
                stub.models[bank][model] = {**body, "content": ""}
                return self.reply(200, {"mental_model_id": model, "operation_id": "initial-refresh"})
            case "PATCH", ["v1", "default", "banks", bank, "mental-models", model]:
                current = stub.models[bank][model]
                if "trigger" in body:
                    body["trigger"] = {**(current["trigger"] or {}), **body["trigger"]}
                current.update(body)
                return self.reply(200, {"id": model, **current})
            case "GET", ["v1", "default", "banks", bank, "directives"]:
                active_only = query.get("active_only") != ["false"]
                rules = [
                    {"id": k, **v} for k, v in stub.directives[bank].items()
                    if not active_only or v["is_active"]
                ]
                items, total = page(rules, query)
                return self.reply(200, {"items": items, "total": total})
            case "POST", ["v1", "default", "banks", bank, "directives"]:
                rule = str(len(stub.directives[bank]))
                stub.directives[bank][rule] = body
                return self.reply(200, {"id": rule, **body})
            case "PATCH", ["v1", "default", "banks", bank, "directives", rule]:
                stub.directives[bank][rule].update(body)
                return self.reply(200, {"id": rule, **stub.directives[bank][rule]})
        return self.reply(404, {"detail": "not found"})

    def do_GET(self):
        self.handle_any("GET")

    def do_POST(self):
        self.handle_any("POST")

    def do_PATCH(self):
        self.handle_any("PATCH")


server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
threading.Thread(target=server.serve_forever, daemon=True).start()
api_url = f"http://127.0.0.1:{server.server_address[1]}/"
temp = tempfile.TemporaryDirectory()
work = Path(temp.name)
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


declared = json.loads(Path(BANKS_JSON).read_text())

first = run(good_key)
assert first.returncode == 0, first.stderr
for bank, declaration in declared.items():
    assert stub.overrides[bank] == declaration["config"], (bank, stub.overrides[bank])
for bank in ("main", "mycroft-casey", "mycroft-viki"):
    assert stub.overrides[bank]["knowledge_page_default_trigger"] == AFTER_CONSOLIDATION

for bank in ("mycroft-casey", "mycroft-viki"):
    config = stub.overrides[bank]
    assert config["default_timezone"] == "Europe/Vienna"
    assert config["memory_defense"] == {
        "enabled": True, "rules": [{"on": "sensitive_data", "action": "redact"}]
    }
    assert config["retain_strategies"]["conversation"]["retain_mission"] == config["retain_mission"]
    assert config["retain_mission"].endswith("Write facts in English and keep names verbatim.")
    assert config["reflect_mission"].endswith("Answer in English or German, depending on the source language.")
    assert config["observations_mission"].startswith("Track the user's stable preferences")
    assert [config["disposition_" + key] for key in ("empathy", "literalism", "skepticism")] == [4, 3, 2]

    models = stub.models[bank]
    assert {k: v["max_tokens"] for k, v in models.items() if k != "no-trigger"} == {
        "user-profile": 2048, "routines-and-schedule": 1024, "active-tasks": 1024
    }
    for definition in declared[bank]["mentalModels"]:
        model = models[definition["id"]]
        for field in ("name", "source_query"):
            assert model[field] == definition[field]
        assert model["trigger"].items() >= AFTER_CONSOLIDATION.items()

    directives = [v for k, v in stub.directives[bank].items() if k != "other"]
    assert len(directives) == 3 and all(rule in directives for rule in declared[bank]["directives"])
    assert {d["name"]: d["priority"] for d in directives if d["is_active"]} == {
        "Don't make the user repeat themselves": 10,
        "Act on what you remember": 8,
        "Respect the people in the user's life": 7,
    }

assert stub.directives["mycroft-casey"]["existing"]["is_active"]
assert stub.directives["mycroft-casey"]["other"] == {"name": "Other", "content": "Keep me", "is_active": True}
profile = stub.models["mycroft-casey"]["user-profile"]
assert profile["content"] == "Existing summary"
assert profile["trigger"] == {**OTHER_SETTINGS, **AFTER_CONSOLIDATION}
assert stub.models["mycroft-casey"]["no-trigger"]["trigger"] == AFTER_CONSOLIDATION
assert stub.models["main"]["user-profile"]["name"] == "Work profile"
assert stub.models["main"]["manual"]["trigger"] == AFTER_CONSOLIDATION
assert stub.models["main"]["cron"]["trigger"] == {**OTHER_SETTINGS, **AFTER_CONSOLIDATION}
assert stub.models["team notes"]["auto"]["trigger"] == {"refresh_after_consolidation": False}
assert not any("main" in p and ("directives" in p or m == "POST") for m, p in stub.log)
assert all("unknown" not in p and len(p) > 3 for _, p in stub.log), stub.log
assert not any("no policy" in p and "mental-models" in p for _, p in stub.log), stub.log
patched = {
    (parts[3], parts[5])
    for method, parts in stub.log
    if method == "PATCH" and "mental-models" in parts
}
assert patched == {
    ("main", "cron"),
    ("main", "manual"),
    ("mycroft-casey", "no-trigger"),
    ("mycroft-casey", "user-profile"),
    ("team notes", "auto"),
}, patched

state = copy.deepcopy((stub.overrides, stub.models, stub.directives))
second = run(good_key)
assert second.returncode == 0, second.stderr
assert (stub.overrides, stub.models, stub.directives) == state, "a second run changed server state"
assert all(m == "GET" or p[-1] == "config" for m, p in stub.log), stub.log

# Resume a partial run without duplicating directives or refreshing existing summaries.
del stub.models["mycroft-viki"]["active-tasks"]
stub.fail_path = "/v1/default/banks/mycroft-viki/directives"
failed = run(good_key)
assert failed.returncode != 0 and "HTTP 500" in failed.stderr, failed.stderr
stub.fail_path = None
retry = run(good_key)
assert retry.returncode == 0, retry.stderr
assert (stub.overrides, stub.models, stub.directives) == state
assert [p[3:] for m, p in stub.log if m == "POST"] == [["mycroft-viki", "mental-models"]]

# A matching id on a page or a non-unique rule name is not safe to adopt.
profile["is_page"] = True
profile["name"] = "Unrelated page"
assert run(good_key).returncode != 0
assert profile["name"] == "Unrelated page"
del profile["is_page"]
profile["name"] = "User Profile"

rules = stub.directives["mycroft-casey"]
rules["duplicate"] = {**rules["existing"], "content": "Another rule"}
assert run(good_key).returncode != 0
assert rules.pop("duplicate")["content"] == "Another rule"

stub.models["team notes"]["back-to-auto"] = {"trigger": {"refresh_after_consolidation": True}}
stub.fail_path = "/v1/default/banks/team%20notes/mental-models"
failed = run(good_key)
assert failed.returncode != 0, "a 500 response must fail the run"
assert "HTTP 500" in failed.stderr, failed.stderr
assert stub.models["team notes"]["back-to-auto"]["trigger"]["refresh_after_consolidation"]
stub.fail_path = None

rejected = run(bad_key)
assert rejected.returncode != 0, "a rejected key must fail the run"
assert "HTTP 401" in rejected.stderr, rejected.stderr

print("hindsight-banks: all checks passed")

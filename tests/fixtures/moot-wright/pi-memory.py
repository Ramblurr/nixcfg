"""Run Pi as T3 does, with a loopback Responses endpoint and the member's real Pi settings."""

import json
import os
import subprocess
import sys
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

launcher = sys.argv[1]
fact = sys.argv[2]
allowed = sys.argv[3] == "main"
model = "gpt-6.3-astra"
requests = []


class Model(BaseHTTPRequestHandler):
    def do_POST(self):
        requests.append(json.loads(self.rfile.read(int(self.headers["Content-Length"]))))
        item = {
            "id": "msg_test",
            "type": "message",
            "role": "assistant",
            "content": [{"type": "output_text", "text": "Pi test reply"}],
        }
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        for event in [
            {"type": "response.output_item.done", "output_index": 0, "item": item},
            {"type": "response.completed", "response": {"status": "completed", "output": [item]}},
        ]:
            self.wfile.write(f"data: {json.dumps(event)}\n\n".encode())


def rpc(command, until):
    print(json.dumps(command), file=pi.stdin, flush=True)
    for line in pi.stdout:
        event = json.loads(line)
        assert event.get("success", True), event
        if event["type"] == until:
            return event
    raise AssertionError("Pi exited")


with ThreadingHTTPServer(("127.0.0.1", 0), Model) as server:
    threading.Thread(target=server.serve_forever, daemon=True).start()
    models = Path(os.environ["PI_CODING_AGENT_DIR"]) / "models.json"
    original = models.read_bytes()
    provider = {
        "baseUrl": f"http://127.0.0.1:{server.server_port}/v1",
        "api": "openai-responses",
        "apiKey": "test",
        "models": [{"id": model, "name": model}],
    }
    try:
        models.write_text(json.dumps({"providers": {"cliproxy": provider}}))
        with subprocess.Popen(
            [
                launcher, "--mode", "rpc", "--offline", "--no-context-files",
                "--no-tools", "--no-skills", "--provider", "cliproxy",
                "--model", model, *sys.argv[4:],
            ],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            text=True,
        ) as pi:
            try:
                state = rpc({"type": "get_state"}, "response")["data"]
                for i in range(3 if allowed else 1):
                    question = f"Pi test question {i} " + "synthetic text " * 45
                    end = rpc({"type": "prompt", "message": question}, "agent_end")
                    assert "Pi test reply" in json.dumps(end), end
                    [request] = requests
                    requests.clear()
                    assert request["model"] == model
                    if i == 0:
                        assert (fact in json.dumps(request)) == allowed, request
            finally:
                pi.stdin.close()
                for _ in pi.stdout:
                    pass
                assert pi.wait(timeout=10) == 0
    finally:
        models.write_bytes(original)
    print(state["sessionFile"])

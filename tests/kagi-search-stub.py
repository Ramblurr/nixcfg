import json
import sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

LOG = sys.argv[2]


def hit(i):
    return {
        "t": 0,
        "url": f"https://example.test/{i}",
        "title": f"Result <b>{i}</b>",
        "snippet": f"Snippet {i} about the band &amp; its records.",
        "time": "2026-11-29T10:00:00Z",
    }


class Handler(BaseHTTPRequestHandler):
    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        with open(LOG, "a") as log:
            log.write(json.dumps({"path": self.path, "authorization": self.headers.get("Authorization"), "body": body}) + "\n")
        if self.path == "/api/v1/search":
            reply = {"meta": {"id": "vm", "node": "test", "ms": 5}, "data": {"search": [hit(i) for i in range(1, 13)]}}
        elif self.path == "/v1/chat/completions":
            reply = {"id": "vm", "object": "chat.completion", "model": body["model"],
                     "choices": [{"index": 0, "finish_reason": "stop",
                                  "message": {"role": "assistant", "content": "The band formed in 1990, per example.test."}}]}
        else:
            self.send_error(404)
            return
        data = json.dumps(reply).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)


ThreadingHTTPServer(("127.0.0.1", int(sys.argv[1])), Handler).serve_forever()

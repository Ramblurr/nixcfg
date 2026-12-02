"""Stand-in for swamp serve: records every request that reaches it as one JSON line."""

import json
import sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

port, log_path = int(sys.argv[1]), sys.argv[2]


def read_body(handler):
    """Read the whole body; return (bytes read, whether it arrived complete)."""
    if handler.headers.get("Transfer-Encoding", "").lower() == "chunked":
        total = 0
        try:
            while True:
                line = handler.rfile.readline()
                if not line:
                    return total, False
                size = int(line.split(b";")[0].strip(), 16)
                if size == 0:
                    handler.rfile.readline()
                    return total, True
                chunk = handler.rfile.read(size)
                total += len(chunk)
                if len(chunk) < size:
                    return total, False
                handler.rfile.readline()
        except (OSError, ValueError):
            return total, False
    length = int(handler.headers.get("Content-Length") or 0)
    try:
        body = handler.rfile.read(length)
    except OSError:
        return 0, False
    return len(body), len(body) == length


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    timeout = 5

    def handle_any(self):
        size, complete = read_body(self)
        with open(log_path, "a") as log:
            log.write(
                json.dumps(
                    {
                        "method": self.command,
                        "target": self.path,
                        "upgrade": self.headers.get("Upgrade"),
                        "bytes": size,
                        "complete": complete,
                    }
                )
                + "\n"
            )
        if complete:
            self.send_response(200)
            self.send_header("Content-Length", "2")
            self.end_headers()
            self.wfile.write(b"ok")

    def log_message(self, *args):
        pass


for method in ("GET", "POST", "PUT", "DELETE", "PATCH", "OPTIONS", "HEAD"):
    setattr(Handler, f"do_{method}", Handler.handle_any)

ThreadingHTTPServer(("127.0.0.1", port), Handler).serve_forever()

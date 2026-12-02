"""Run the Connect heartbeat check against local TLS servers that misbehave."""

import pathlib
import socket
import ssl
import subprocess
import sys
import tempfile
import threading
import time
import unittest

CHECK = sys.argv.pop(1)
REQUEST = (
    b"GET /heartbeat HTTP/1.1\r\nHost: 127.0.0.1\r\n"
    b"Connection: close\r\n\r\n"
)
CONNECT = (
    b"HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n"
    b"Date: Wed, 02 Dec 2026 09:22:31 GMT\r\nContent-Length: 1\r\n"
    b"Connection: close\r\n\r\n."
)


def certificate(directory, name):
    key, cert = directory / f"{name}.key", directory / f"{name}.crt"
    subprocess.run(
        ["openssl", "req", "-x509", "-newkey", "ec", "-pkeyopt",
         "ec_paramgen_curve:prime256v1", "-nodes", "-days", "1",
         "-subj", f"/CN={name}", "-addext", "subjectAltName=IP:127.0.0.1",
         "-keyout", key, "-out", cert],
        check=True, capture_output=True,
    )
    return cert, key


def serve(listener, context, respond, requests):
    conn, _ = listener.accept()
    with conn:
        if context is None:
            time.sleep(10)
            return
        try:
            with context.wrap_socket(conn, server_side=True) as tls:
                requests.append(tls.recv(4096))
                respond(tls)
        except (OSError, ssl.SSLError):
            pass


def reply(response, close_notify=True):
    def respond(tls):
        tls.sendall(response)
        if close_notify:
            tls.unwrap()
    return respond


def drip(tls):
    while True:
        tls.sendall(b"H")
        time.sleep(0.5)


def flood(tls):
    while True:
        tls.sendall(CONNECT + b"x" * 4096)


class HeartbeatTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.directory = pathlib.Path(tempfile.mkdtemp())
        cls.cert, key = certificate(cls.directory, "connect")
        cls.other, _ = certificate(cls.directory, "other")
        cls.context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        cls.context.load_cert_chain(cls.cert, key)

    def check(self, respond, ca=None, tls=True):
        listener = socket.create_server(("127.0.0.1", 0))
        self.requests = []
        server = threading.Thread(
            target=serve,
            args=(listener, self.context if tls else None, respond,
                  self.requests),
            daemon=True,
        )
        server.start()
        start = time.monotonic()
        result = subprocess.run(
            [CHECK, ca or self.cert, "127.0.0.1",
             str(listener.getsockname()[1])],
            capture_output=True, timeout=10,
        )
        self.elapsed = time.monotonic() - start
        listener.close()
        self.assertLess(self.elapsed, 3)
        return result.returncode

    def test_connect_response_with_server_close(self):
        self.assertEqual(self.check(reply(CONNECT)), 0)
        self.assertEqual(self.requests, [REQUEST])

    def test_content_length_with_leading_zero(self):
        response = CONNECT.replace(b"Content-Length: 1", b"Content-Length: 01")
        self.assertEqual(self.check(reply(response)), 0)

    def test_header_name_with_whitespace(self):
        response = CONNECT.replace(
            b"Connection: close", b"Transfer-Encoding : chunked"
        )
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_slow_drip(self):
        self.assertNotEqual(self.check(drip), 0)

    def test_truncated_body(self):
        response = CONNECT.replace(b"Content-Length: 1", b"Content-Length: 5")
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_missing_body(self):
        self.assertNotEqual(self.check(reply(CONNECT[:-1])), 0)

    def test_missing_content_length(self):
        response = CONNECT.replace(b"Content-Length: 1\r\n", b"")
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_chunked_body(self):
        response = CONNECT.replace(
            b"Content-Length: 1", b"Transfer-Encoding: chunked"
        )[:-1] + b"1\r\n.\r\n0\r\n\r\n"
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_garbage_status_line(self):
        response = b"garbage 200\r\nContent-Length: 1\r\n\r\n."
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_status_line_without_reason_separator(self):
        response = CONNECT.replace(b"200 OK", b"200")
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_non_200(self):
        response = CONNECT.replace(b"200 OK", b"503 Service Unavailable")
        self.assertNotEqual(self.check(reply(response)), 0)

    def test_close_without_close_notify(self):
        self.assertNotEqual(self.check(reply(CONNECT, close_notify=False)), 0)

    def test_oversized_response(self):
        self.assertNotEqual(self.check(flood), 0)
        self.assertLess(self.elapsed, 1)

    def test_wrong_ca(self):
        self.assertNotEqual(self.check(reply(CONNECT), ca=self.other), 0)

    def test_server_never_answers(self):
        self.assertNotEqual(self.check(None, tls=False), 0)

    def test_nothing_listening(self):
        port = socket.create_server(("127.0.0.1", 0))
        address = port.getsockname()[1]
        port.close()
        result = subprocess.run(
            [CHECK, self.cert, "127.0.0.1", str(address)],
            capture_output=True, timeout=10,
        )
        self.assertNotEqual(result.returncode, 0)


if __name__ == "__main__":
    unittest.main(verbosity=2)

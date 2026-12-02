import re
import signal
import socket
import ssl
import sys

LIMIT = 4096
STATUS = re.compile(rb"HTTP/1\.[01] 200 [^\r\n]*")
NAME = re.compile(rb"[!#$%&'*+.^_`|~0-9A-Za-z-]+")
DIGITS = re.compile(rb"[0-9]+")


def fetch(ca, host, port):
    request = (
        f"GET /heartbeat HTTP/1.1\r\nHost: {host}\r\n"
        "Connection: close\r\n\r\n"
    )
    ctx = ssl.create_default_context(cafile=ca)
    with socket.create_connection((host, port), timeout=2) as raw:
        with ctx.wrap_socket(
            raw, server_hostname=host, suppress_ragged_eofs=False
        ) as tls:
            tls.sendall(request.encode())
            data = b""
            while chunk := tls.recv(LIMIT + 1 - len(data)):
                data += chunk
                if len(data) > LIMIT:
                    sys.exit(f"response exceeds {LIMIT} bytes")
            return data


def healthy(response):
    head, separator, body = response.partition(b"\r\n\r\n")
    status, *fields = head.split(b"\r\n")
    headers = {}
    for field in fields:
        name, colon, value = field.partition(b":")
        if not colon or NAME.fullmatch(name) is None:
            return False
        headers.setdefault(name.lower(), []).append(value.strip())
    return (
        bool(separator)
        and STATUS.fullmatch(status) is not None
        and b"transfer-encoding" not in headers
        and len(lengths := headers.get(b"content-length", [])) == 1
        and DIGITS.fullmatch(lengths[0]) is not None
        and int(lengths[0]) == len(body)
    )


signal.alarm(2)
ca, host, port = sys.argv[1], sys.argv[2], int(sys.argv[3])
sys.exit(0 if healthy(fetch(ca, host, port)) else 1)

import base64, json, socket, ssl, sys, threading

mode = sys.argv[1]


def record(log, entry):
    with open(log, "a") as f:
        f.write(json.dumps(entry) + "\n")


def splice(a, b):
    def pump(src, dst):
        try:
            while data := src.recv(65536):
                dst.sendall(data)
        except OSError:
            pass
        finally:
            for s in (src, dst):
                try:
                    s.shutdown(socket.SHUT_RDWR)
                except OSError:
                    pass

    threading.Thread(target=pump, args=(a, b), daemon=True).start()
    pump(b, a)


def proxy(address, port, log, routes):
    table = dict(r.split("=") for r in routes.split(","))
    server = socket.create_server((address, port), reuse_port=True)

    def handle(conn):
        f = conn.makefile("rb")
        line = f.readline().decode().strip()
        while f.readline() not in (b"\r\n", b"\n", b""):
            pass
        method, target, _ = line.split(" ", 2)
        upstream = table.get(target) if method == "CONNECT" else None
        record(log, {"method": method, "target": target, "routed": upstream is not None})
        if upstream is None:
            conn.sendall(b"HTTP/1.1 403 Forbidden\r\ncontent-length: 0\r\n\r\n")
            conn.close()
            return
        host, p = upstream.rsplit(":", 1)
        up = socket.create_connection((host, int(p)))
        conn.sendall(b"HTTP/1.1 200 Connection established\r\n\r\n")
        splice(conn, up)

    while True:
        conn, _ = server.accept()
        threading.Thread(target=handle, args=(conn,), daemon=True).start()


def smtp(address, port, cert, key, log):
    tls = ssl.create_default_context(ssl.Purpose.CLIENT_AUTH)
    tls.load_cert_chain(cert, key)
    server = socket.create_server((address, port), reuse_port=True)

    def handle(raw):
        try:
            conn = tls.wrap_socket(raw, server_side=True)
        except (ssl.SSLError, OSError) as e:
            record(log, {"error": str(e)})
            return
        f = conn.makefile("rb")
        say = lambda s: conn.sendall(s.encode() + b"\r\n")
        session = {"auth": None, "from": None, "rcpt": []}
        say("220 smtp.example.org ESMTP fixture")
        while line := f.readline():
            text = line.decode().rstrip("\r\n")
            verb = text.split(" ", 1)[0].upper()
            if verb in ("EHLO", "HELO"):
                say("250-smtp.example.org")
                say("250-8BITMIME")
                say("250-ENHANCEDSTATUSCODES")
                say("250-AUTH PLAIN LOGIN")
                say("250 SIZE 10485760")
            elif verb == "AUTH":
                parts = text.split(" ")
                mech = parts[1].upper()
                if mech == "PLAIN":
                    if len(parts) > 2:
                        blob = parts[2]
                    else:
                        say("334 ")
                        blob = f.readline().decode().strip()
                    _, user, password = base64.b64decode(blob).decode().split("\0")
                else:
                    say("334 VXNlcm5hbWU6")
                    user = base64.b64decode(f.readline().strip()).decode()
                    say("334 UGFzc3dvcmQ6")
                    password = base64.b64decode(f.readline().strip()).decode()
                session["auth"] = {"mechanism": mech, "user": user, "password": password}
                say("235 2.7.0 Authenticated")
            elif verb == "MAIL":
                session["from"] = text
                say("250 2.1.0 OK")
            elif verb == "RCPT":
                session["rcpt"].append(text)
                say("250 2.1.5 OK")
            elif verb == "DATA":
                say("354 End data with <CR><LF>.<CR><LF>")
                body = []
                while (l := f.readline()) not in (b".\r\n", b".\n", b""):
                    body.append(l.decode(errors="replace"))
                record(log, session | {"data": "".join(body)})
                session["rcpt"] = []
                say("250 2.0.0 queued")
            elif verb in ("RSET", "NOOP"):
                say("250 2.0.0 OK")
            elif verb == "QUIT":
                say("221 2.0.0 Bye")
                break
            else:
                say("502 5.5.2 not implemented")
        conn.close()

    while True:
        raw, _ = server.accept()
        threading.Thread(target=handle, args=(raw,), daemon=True).start()


if mode == "proxy":
    proxy(sys.argv[2], int(sys.argv[3]), sys.argv[4], sys.argv[5])
else:
    smtp(sys.argv[2], int(sys.argv[3]), *sys.argv[4:7])

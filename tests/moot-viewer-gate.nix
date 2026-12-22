{ pkgs }:
let
  inherit (pkgs) lib;
  helper = import ../lib/moot-viewer-gate.nix { inherit lib; };
  vmDefaults = import ./lib/vm-defaults.nix;

  evalGuest =
    extra:
    lib.evalModules {
      modules = [
        (
          { lib, ... }:
          {
            options = {
              assertions = lib.mkOption {
                type = lib.types.listOf lib.types.attrs;
                default = [ ];
              };
              systemd = {
                services = lib.mkOption {
                  type = lib.types.attrsOf lib.types.anything;
                  default = { };
                };
                sockets = lib.mkOption {
                  type = lib.types.attrsOf lib.types.anything;
                  default = { };
                };
              };
              networking.nftables = {
                enable = lib.mkOption {
                  type = lib.types.bool;
                  default = false;
                };
                tables = lib.mkOption {
                  type = lib.types.attrsOf lib.types.anything;
                  default = { };
                };
              };
            };
          }
        )
        ../modules/microvm-guest/moot-viewer-gate.nix
        extra
      ];
      specialArgs = { inherit pkgs; };
    };

  failedMessages = eval: map (a: a.message) (lib.filter (a: !a.assertion) eval.config.assertions);

  disabledByDefault = evalGuest { };
  memberDisabledByDefault = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      tailnet = "example.ts.net";
      members.casey = {
        uid = 2101;
        viewerPort = helper.viewerPortForSlot 0;
        ownerLogin = "casey@example.test";
      };
    };
  };
  enabledPair = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      tailnet = "example.ts.net";
      members = {
        casey = {
          enable = true;
          uid = 2101;
          viewerPort = helper.viewerPortForSlot 0;
          ownerLogin = "casey@example.test";
        };
        viki = {
          enable = true;
          uid = 2102;
          viewerPort = helper.viewerPortForSlot 1;
          ownerLogin = "viki@example.test";
        };
      };
    };
  };
  badHostUpper = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      members.casey = {
        enable = true;
        uid = 2101;
        viewerPort = 3981;
        ownerLogin = "casey@example.test";
        viewerHost = "WRIGHT-CASEY-BROWSER.example.ts.net";
      };
    };
  };
  badHostPort = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      members.casey = {
        enable = true;
        uid = 2101;
        viewerPort = 3981;
        ownerLogin = "casey@example.test";
        viewerHost = "wright-casey-browser.example.ts.net:443";
      };
    };
  };
  badLogin = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      tailnet = "example.ts.net";
      members.casey = {
        enable = true;
        uid = 2101;
        viewerPort = 3981;
        ownerLogin = "casey' or true";
      };
    };
  };
  badSocket = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      tailnet = "example.ts.net";
      members.casey = {
        enable = true;
        uid = 2101;
        viewerPort = 3981;
        ownerLogin = "casey@example.test";
        socketPath = "/run/user/2102/mycroft-browser/selkies.sock";
      };
    };
  };
  duplicatePort = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      tailnet = "example.ts.net";
      members = {
        casey = {
          enable = true;
          uid = 2101;
          viewerPort = 3981;
          ownerLogin = "casey@example.test";
        };
        viki = {
          enable = true;
          uid = 2102;
          viewerPort = 3981;
          ownerLogin = "viki@example.test";
        };
      };
    };
  };
  sameAddress = evalGuest {
    modules.microvm-guest.mootViewerGate = {
      enable = true;
      tapHostAddress = "10.77.0.2";
      guestAddress = "10.77.0.2";
      tailnet = "example.ts.net";
      members.casey = {
        enable = true;
        uid = 2101;
        viewerPort = 3981;
        ownerLogin = "casey@example.test";
      };
    };
  };

  evalChecks = [
    {
      name = "port-formula-slot-and-splitter";
      ok =
        helper.viewerPortForSlot 0 == 3981
        && helper.viewerPortForSlot 1 == 3982
        && helper.viewerPortForSplitter 3881 == 3981
        && helper.viewerPortForSplitter 3882 == 3982;
    }
    {
      name = "disabled-by-default";
      ok =
        disabledByDefault.config.modules.microvm-guest.mootViewerGate.enabledMembers == [ ]
        && disabledByDefault.config.modules.microvm-guest.mootViewerGate.ingressPorts == [ ]
        && disabledByDefault.config.modules.microvm-guest.mootViewerGate.memberViewerUrls == { }
        && (disabledByDefault.config.systemd.services or { }) == { }
        && (disabledByDefault.config.systemd.sockets or { }) == { }
        && (disabledByDefault.config.networking.nftables.tables or { }) == { };
    }
    {
      name = "member-disabled-by-default";
      ok =
        memberDisabledByDefault.config.modules.microvm-guest.mootViewerGate.enabledMembers == [ ]
        && memberDisabledByDefault.config.modules.microvm-guest.mootViewerGate.ingressPorts == [ ]
        && (memberDisabledByDefault.config.systemd.services or { }) == { };
    }
    {
      name = "enabled-pair-outputs";
      ok =
        failedMessages enabledPair == [ ]
        &&
          enabledPair.config.modules.microvm-guest.mootViewerGate.ingressPorts == [
            3981
            3982
          ]
        &&
          enabledPair.config.modules.microvm-guest.mootViewerGate.memberViewerOrigins == {
            casey = "https://wright-casey-browser.example.ts.net";
            viki = "https://wright-viki-browser.example.ts.net";
          }
        &&
          enabledPair.config.modules.microvm-guest.mootViewerGate.memberViewerUrls == {
            casey = "https://wright-casey-browser.example.ts.net/";
            viki = "https://wright-viki-browser.example.ts.net/";
          }
        &&
          enabledPair.config.modules.microvm-guest.mootViewerGate.members.casey.socketPath
          == "/run/user/2101/mycroft-browser/selkies.sock"
        &&
          enabledPair.config.modules.microvm-guest.mootViewerGate.members.viki.socketPath
          == "/run/user/2102/mycroft-browser/selkies.sock"
        && helper.socketPathFor 2101 == "/run/user/2101/mycroft-browser/selkies.sock"
        &&
          helper.viewerOriginFor {
            name = "wright-casey";
            tailnet = "example.ts.net";
          } == "https://wright-casey-browser.example.ts.net"
        && enabledPair.config.systemd.services ? viewer-gate-casey
        && enabledPair.config.systemd.services ? viewer-gate-viki
        && enabledPair.config.systemd.sockets ? viewer-gate-casey
        && enabledPair.config.systemd.sockets ? viewer-gate-viki
        && enabledPair.config.networking.nftables.tables ? moot-viewer-gate;
    }
    {
      name = "rejects-uppercase-host";
      ok = failedMessages badHostUpper != [ ];
    }
    {
      name = "rejects-host-with-port";
      ok = failedMessages badHostPort != [ ];
    }
    {
      name = "rejects-invalid-login";
      ok = failedMessages badLogin != [ ];
    }
    {
      name = "rejects-non-owner-socket";
      ok = failedMessages badSocket != [ ];
    }
    {
      name = "rejects-duplicate-port";
      ok = failedMessages duplicatePort != [ ];
    }
    {
      name = "rejects-equal-tap-and-guest-address";
      ok = failedMessages sameAddress != [ ];
    }
  ];

  failedEvalChecks = lib.filter (check: !check.ok) evalChecks;
  assertEvalChecks =
    if failedEvalChecks == [ ] then
      true
    else
      throw "tests/moot-viewer-gate.nix eval checks failed: ${
        lib.concatStringsSep ", " (map (c: c.name) failedEvalChecks)
      }";

  echoFixture = pkgs.writeText "viewer-echo-fixture.py" ''
    import base64
    import hashlib
    import json
    import os
    import socket
    import struct
    import sys
    import threading

    sock_path = sys.argv[1]
    GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

    def parse_http(conn):
        buf = b""
        while b"\r\n\r\n" not in buf:
            chunk = conn.recv(4096)
            if not chunk:
                return None
            buf += chunk
        head, rest = buf.split(b"\r\n\r\n", 1)
        lines = head.decode("iso-8859-1").split("\r\n")
        method, target, _ = lines[0].split(" ", 2)
        headers = {}
        for line in lines[1:]:
            if ":" in line:
                k, v = line.split(":", 1)
                headers.setdefault(k.strip().lower(), []).append(v.strip())
        return method, target, headers, rest

    def read_exact(conn, buf, n):
        while len(buf) < n:
            chunk = conn.recv(n - len(buf))
            if not chunk:
                raise EOFError("unexpected EOF")
            buf += chunk
        return buf[:n], buf[n:]

    def recv_ws_frame(conn, buf):
        hdr, buf = read_exact(conn, buf, 2)
        b0, b1 = hdr[0], hdr[1]
        opcode = b0 & 0x0F
        masked = bool(b1 & 0x80)
        length = b1 & 0x7F
        if length == 126:
            ext, buf = read_exact(conn, buf, 2)
            length = struct.unpack("!H", ext)[0]
        elif length == 127:
            ext, buf = read_exact(conn, buf, 8)
            length = struct.unpack("!Q", ext)[0]
        mask = b""
        if masked:
            mask, buf = read_exact(conn, buf, 4)
        payload, buf = read_exact(conn, buf, length)
        if masked:
            payload = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
        return opcode, payload, buf

    def send_ws_text(conn, text):
        data = text.encode("utf-8")
        if len(data) < 126:
            header = bytes([0x81, len(data)])
        else:
            header = bytes([0x81, 126]) + struct.pack("!H", len(data))
        conn.sendall(header + data)

    def handle(conn):
        try:
            parsed = parse_http(conn)
            if not parsed:
                return
            method, target, headers, rest = parsed
            upgrade = any("websocket" in v.lower() for v in headers.get("upgrade", []))
            if upgrade and "sec-websocket-key" in headers:
                key = headers["sec-websocket-key"][0]
                accept = base64.b64encode(hashlib.sha1((key + GUID).encode()).digest()).decode()
                resp = (
                    "HTTP/1.1 101 Switching Protocols\r\n"
                    "Upgrade: websocket\r\n"
                    "Connection: Upgrade\r\n"
                    f"Sec-WebSocket-Accept: {accept}\r\n"
                    "Set-Cookie: upstream-ws-leak=1; Path=/\r\n"
                    "WWW-Authenticate: Basic realm=\"bad\"\r\n"
                    "\r\n"
                )
                conn.sendall(resp.encode("iso-8859-1"))
                send_ws_text(conn, json.dumps({"event": "connected", "path": target, "headers": headers}))
                opcode, payload, _ = recv_ws_frame(conn, rest)
                if opcode == 1:
                    send_ws_text(conn, "echo:" + payload.decode("utf-8"))
                return

            body = json.dumps({"method": method, "path": target, "headers": headers}).encode("utf-8")
            resp = (
                "HTTP/1.1 200 OK\r\n"
                "Content-Type: application/json\r\n"
                f"Content-Length: {len(body)}\r\n"
                "Set-Cookie: upstream-http-leak=1; Path=/\r\n"
                "WWW-Authenticate: Basic realm=\"bad\"\r\n"
                "Connection: close\r\n"
                "\r\n"
            ).encode("iso-8859-1")
            if method == "HEAD":
                conn.sendall(resp)
            else:
                conn.sendall(resp + body)
        finally:
            conn.close()

    os.makedirs(os.path.dirname(sock_path), mode=0o700, exist_ok=True)
    if os.path.exists(sock_path):
        os.unlink(sock_path)
    srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    srv.bind(sock_path)
    srv.listen(32)
    while True:
        c, _ = srv.accept()
        threading.Thread(target=handle, args=(c,), daemon=True).start()
  '';

  probeScript = pkgs.writeText "viewer-gate-probes.py" ''
    import base64
    import json
    import os
    import socket
    import struct
    import sys

    def raw_http(host, port, method, path, headers, source_ip=None, timeout=5):
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(timeout)
        if source_ip:
            s.bind((source_ip, 0))
        s.connect((host, port))
        lines = [f"{method} {path} HTTP/1.1"]
        for k, v in headers:
            lines.append(f"{k}: {v}")
        lines.append("Connection: close")
        req = ("\r\n".join(lines) + "\r\n\r\n").encode("iso-8859-1")
        s.sendall(req)
        chunks = []
        while True:
            data = s.recv(65536)
            if not data:
                break
            chunks.append(data)
        s.close()
        raw = b"".join(chunks)
        head, _, body = raw.partition(b"\r\n\r\n")
        head_lines = head.decode("iso-8859-1").split("\r\n")
        status = int(head_lines[0].split(" ", 2)[1])
        resp_headers = {}
        for line in head_lines[1:]:
            if ":" in line:
                k, v = line.split(":", 1)
                resp_headers.setdefault(k.strip().lower(), []).append(v.strip())
        return status, resp_headers, body

    def raw_ws(host, port, path, headers, send_text=None, expect_frames=1, source_ip=None, timeout=5):
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(timeout)
        if source_ip:
            s.bind((source_ip, 0))
        s.connect((host, port))
        key = base64.b64encode(os.urandom(16)).decode("ascii")
        lines = [f"GET {path} HTTP/1.1"]
        has_key = any(k.lower() == "sec-websocket-key" for k, _ in headers)
        has_ver = any(k.lower() == "sec-websocket-version" for k, _ in headers)
        for k, v in headers:
            lines.append(f"{k}: {v}")
        if not has_key:
            lines.append(f"Sec-WebSocket-Key: {key}")
        if not has_ver:
            lines.append("Sec-WebSocket-Version: 13")
        s.sendall(("\r\n".join(lines) + "\r\n\r\n").encode("iso-8859-1"))
        buf = b""
        while b"\r\n\r\n" not in buf:
            chunk = s.recv(4096)
            if not chunk:
                break
            buf += chunk
        head, _, rest = buf.partition(b"\r\n\r\n")
        head_lines = head.decode("iso-8859-1").split("\r\n")
        status = int(head_lines[0].split(" ", 2)[1])
        resp_headers = {}
        for line in head_lines[1:]:
            if ":" in line:
                k, v = line.split(":", 1)
                resp_headers.setdefault(k.strip().lower(), []).append(v.strip())
        frames = []
        if status == 101:
            def read_exact(n):
                nonlocal rest
                while len(rest) < n:
                    chunk = s.recv(65536)
                    if not chunk:
                        raise EOFError("ws EOF")
                    rest += chunk
                out, rest = rest[:n], rest[n:]
                return out

            def recv_frame():
                hdr = read_exact(2)
                opcode = hdr[0] & 0x0F
                masked = bool(hdr[1] & 0x80)
                length = hdr[1] & 0x7F
                if length == 126:
                    length = struct.unpack("!H", read_exact(2))[0]
                elif length == 127:
                    length = struct.unpack("!Q", read_exact(8))[0]
                mask = read_exact(4) if masked else b""
                payload = read_exact(length)
                if masked:
                    payload = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
                return opcode, payload

            def send_masked_text(text):
                payload = text.encode("utf-8")
                mask = b"\x12\x34\x56\x78"
                masked = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
                hdr = bytes([0x81, 0x80 | len(payload)]) + mask
                s.sendall(hdr + masked)

            if send_text is not None:
                op, data = recv_frame()
                frames.append((op, data))
                send_masked_text(send_text)
                op2, data2 = recv_frame()
                frames.append((op2, data2))
            else:
                for _ in range(expect_frames):
                    op, data = recv_frame()
                    frames.append((op, data))
        s.close()
        return status, resp_headers, frames

    def check_security_headers(resp_headers, context):
        assert resp_headers.get("content-security-policy") == ["frame-ancestors 'none'"], f"{context}: csp={resp_headers}"
        assert resp_headers.get("x-frame-options") == ["DENY"], f"{context}: xfo={resp_headers}"
        assert resp_headers.get("referrer-policy") == ["no-referrer"], f"{context}: rp={resp_headers}"
        assert resp_headers.get("x-content-type-options") == ["nosniff"], f"{context}: xcto={resp_headers}"
        assert resp_headers.get("cross-origin-resource-policy") == ["same-origin"], f"{context}: corp={resp_headers}"
        assert resp_headers.get("cross-origin-opener-policy") == ["same-origin"], f"{context}: coop={resp_headers}"
        assert "set-cookie" not in resp_headers, f"{context}: set-cookie leaked: {resp_headers}"
        assert "www-authenticate" not in resp_headers, f"{context}: www-authenticate leaked: {resp_headers}"

    def run_host_sim_suite():
        casey_host = "wright-casey-browser.example.ts.net"
        casey_origin = f"https://{casey_host}"
        casey_login = "casey@example.test"
        viki_host = "wright-viki-browser.example.ts.net"
        viki_origin = f"https://{viki_host}"
        viki_login = "viki@example.test"

        st, hdrs, body = raw_http(
            "10.77.0.2", 3981, "GET", "/",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "none"),
                ("Sec-Fetch-Mode", "navigate"),
                ("Sec-Fetch-Dest", "document"),
            ],
            source_ip="10.77.0.1",
        )
        assert st == 200, f"top-level launch expected 200, got {st}"
        assert b"selkies-core.js" in body, "top-level HTML missing selkies-core.js"
        check_security_headers(hdrs, "top-level launch")

        for path in [
            "/selkies-core.js",
            "/manifest.json",
            "/favicon.ico",
            "/unfocused.svg",
            "/assets/inter-LICENSE.txt",
        ]:
            st, hdrs, _ = raw_http(
                "10.77.0.2", 3981, "GET", path,
                [
                    ("Host", casey_host),
                    ("Tailscale-User-Login", casey_login),
                    ("Tailscale-Node-Tags", ""),
                    ("Sec-Fetch-Site", "same-origin"),
                ],
                source_ip="10.77.0.1",
            )
            assert st == 200, f"static {path} expected 200, got {st}"
            check_security_headers(hdrs, f"static {path}")

        st, hdrs, _ = raw_http(
            "10.77.0.2", 3981, "HEAD", "/",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip="10.77.0.1",
        )
        assert st == 200, f"HEAD / expected 200, got {st}"
        check_security_headers(hdrs, "HEAD /")

        st, hdrs, body = raw_http(
            "10.77.0.2", 3981, "GET", "/api/status",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
                ("Sec-Fetch-Mode", "cors"),
                ("Sec-Fetch-Dest", "empty"),
            ],
            source_ip="10.77.0.1",
        )
        assert st == 200, f"GET /api/status expected 200, got {st}"
        status_json = json.loads(body.decode("utf-8"))
        assert status_json["current_mode"] == "websockets", status_json
        assert status_json["enable_dual_mode"] is False, status_json
        assert status_json["pelorus"] is False, status_json
        check_security_headers(hdrs, "GET /api/status")

        st, hdrs, _ = raw_http(
            "10.77.0.2", 3981, "GET", "/api/websockets",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
                ("Sec-Fetch-Mode", "cors"),
                ("Sec-Fetch-Dest", "empty"),
            ],
            source_ip="10.77.0.1",
        )
        assert st == 204, f"reconnect probe GET /api/websockets expected 204 from Selkies, got {st}"
        check_security_headers(hdrs, "reconnect probe")

        st, hdrs, frames = raw_ws(
            "10.77.0.2", 3981, "/api/websockets",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Connection", "Upgrade"),
                ("Upgrade", "websocket"),
                ("Origin", casey_origin),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            expect_frames=1,
            source_ip="10.77.0.1",
        )
        assert st == 101, f"Selkies WS upgrade expected 101, got {st}"
        assert len(frames) == 1 and len(frames[0][1]) > 0, f"expected live Selkies frame, got {frames}"
        assert "set-cookie" not in hdrs, hdrs

        st, _, _ = raw_http(
            "10.77.0.2", 3981, "HEAD", "/",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip="10.77.0.1",
        )
        assert st == 200, f"reconnect HEAD / expected 200, got {st}"
        st, _, _ = raw_http(
            "10.77.0.2", 3981, "GET", "/api/websockets",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip="10.77.0.1",
        )
        assert st == 204, f"reconnect GET /api/websockets expected 204, got {st}"
        st, _, frames2 = raw_ws(
            "10.77.0.2", 3981, "/api/websockets",
            [
                ("Host", casey_host),
                ("Tailscale-User-Login", casey_login),
                ("Tailscale-Node-Tags", ""),
                ("Connection", "keep-alive, Upgrade"),
                ("Upgrade", "websocket"),
                ("Origin", casey_origin),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            expect_frames=1,
            source_ip="10.77.0.1",
        )
        assert st == 101, f"Firefox-style WS reconnect expected 101, got {st}"
        assert len(frames2) == 1 and len(frames2[0][1]) > 0, frames2

        http_deny_cases = [
            ("wrong-owner-viki-to-casey", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", viki_login)]),
            ("wrong-owner-casey-to-viki", 3982, "GET", "/", [("Host", viki_host), ("Tailscale-User-Login", casey_login)]),
            ("missing-login", 3981, "GET", "/", [("Host", casey_host)]),
            ("empty-login", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", "")]),
            ("tagged-node-with-login", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Tailscale-Node-Tags", "tag:moot-homestead")]),
            ("dup-login-owner-first", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Tailscale-User-Login", viki_login)]),
            ("dup-login-owner-last", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", viki_login), ("Tailscale-User-Login", casey_login)]),
            ("wrong-host-sibling", 3981, "GET", "/", [("Host", "wright-casey.example.ts.net"), ("Tailscale-User-Login", casey_login)]),
            ("wrong-host-other-member", 3981, "GET", "/", [("Host", viki_host), ("Tailscale-User-Login", casey_login)]),
            ("wrong-host-ip", 3981, "GET", "/", [("Host", "10.77.0.2:3981"), ("Tailscale-User-Login", casey_login)]),
            ("non-canonical-host-443", 3981, "GET", "/", [("Host", f"{casey_host}:443"), ("Tailscale-User-Login", casey_login)]),
            ("non-canonical-host-8443", 3981, "GET", "/", [("Host", f"{casey_host}:8443"), ("Tailscale-User-Login", casey_login)]),
            ("non-canonical-host-upper", 3981, "GET", "/", [("Host", casey_host.upper()), ("Tailscale-User-Login", casey_login)]),
            ("sibling-origin-http", 3981, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", "https://wright-casey.example.ts.net")]),
            ("other-member-origin-http", 3981, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", viki_origin)]),
            ("cross-site-origin-http", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", "https://evil.example")]),
            ("http-scheme-origin", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", f"http://{casey_host}")]),
            ("port-443-origin", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", f"{casey_origin}:443")]),
            ("null-origin", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", "null")]),
            ("empty-origin", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", "")]),
            ("dup-origin", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Origin", "https://evil.example")]),
            ("same-site-root", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-site"), ("Sec-Fetch-Mode", "navigate"), ("Sec-Fetch-Dest", "document")]),
            ("cross-site-root", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "cross-site"), ("Sec-Fetch-Mode", "navigate"), ("Sec-Fetch-Dest", "document")]),
            ("same-site-status", 3981, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-site")]),
            ("same-site-reconnect-probe", 3981, "GET", "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-site")]),
            ("none-site-status", 3981, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "none")]),
            ("framing-iframe", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin"), ("Sec-Fetch-Dest", "iframe")]),
            ("framing-frame", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Dest", "frame")]),
            ("framing-embed", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Dest", "embed")]),
            ("framing-object", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Dest", "object")]),
            ("framing-fencedframe", 3981, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Dest", "FENCEDFRAME")]),
            ("blocked-diagnostics", 3981, "GET", "/api/diagnostics", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-metrics", 3981, "GET", "/api/metrics", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-sessions", 3981, "GET", "/api/sessions", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-session", 3981, "GET", "/api/session", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-turn", 3981, "GET", "/api/turn", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-health", 3981, "GET", "/api/health", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-pelorus-dir", 3981, "GET", "/pelorus/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-pelorus-index", 3981, "GET", "/pelorus/index.html", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-post-switch", 3981, "POST", "/api/switch", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-post-tokens", 3981, "POST", "/api/tokens", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-post-upload", 3981, "POST", "/api/upload", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-post-status", 3981, "POST", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-delete-session", 3981, "DELETE", "/api/sessions/1", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("blocked-options", 3981, "OPTIONS", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("encoded-traversal", 3981, "GET", "/assets/..%2fapi/diagnostics", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("encoded-dots", 3981, "GET", "/%2e%2e/api/diagnostics", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
            ("double-slash", 3981, "GET", "//api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Sec-Fetch-Site", "same-origin")]),
        ]
        for name, port, method, path, hdrs in http_deny_cases:
            st, resp_hdrs, _ = raw_http("10.77.0.2", port, method, path, hdrs, source_ip="10.77.0.1")
            assert st == 403, f"HTTP deny case {name} expected 403, got {st}"
            check_security_headers(resp_hdrs, f"HTTP deny {name}")

        ws_deny_cases = [
            ("ws-wrong-owner", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", viki_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-missing-login", 3981, "/api/websockets", [("Host", casey_host), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-empty-login", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", ""), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-missing-origin", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-empty-origin", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", ""), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-sibling-origin", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", "https://wright-casey.example.ts.net"), ("Sec-Fetch-Site", "same-site")]),
            ("ws-other-member-origin", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", viki_origin), ("Sec-Fetch-Site", "same-site")]),
            ("ws-http-origin", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", f"http://{casey_host}"), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-same-site-sec-fetch", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-site")]),
            ("ws-cross-site-sec-fetch", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "cross-site")]),
            ("ws-none-sec-fetch", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "none")]),
            ("ws-wrong-path", 3981, "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-wrong-upgrade-proto", 3981, "/api/websockets", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "h2c"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-wrong-host", 3981, "/api/websockets", [("Host", f"{casey_host}:443"), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
        ]
        for name, port, path, hdrs in ws_deny_cases:
            st, resp_hdrs, _ = raw_ws("10.77.0.2", port, path, hdrs, source_ip="10.77.0.1")
            assert st == 403, f"WS deny case {name} expected 403, got {st}"
            check_security_headers(resp_hdrs, f"WS deny {name}")

        stripped_names = [
            "cookie",
            "authorization",
            "selkies-authorization",
            "proxy-authorization",
            "tailscale-user-login",
            "tailscale-user-name",
            "tailscale-user-profile-pic",
            "tailscale-node-name",
            "tailscale-node-tags",
            "tailscale-node-user",
            "x-forwarded-for",
            "x-forwarded-proto",
            "x-forwarded-host",
            "forwarded",
        ]
        strip_probe_headers = [
            ("Host", viki_host),
            ("Tailscale-User-Login", viki_login),
            ("Tailscale-User-Name", "Viki"),
            ("Tailscale-User-Profile-Pic", "https://example.test/pic.png"),
            ("Tailscale-Node-Name", "viki-phone.example.ts.net"),
            ("Tailscale-Node-Tags", ""),
            ("Tailscale-Node-User", ""),
            ("Cookie", "t3_session=forged-secret"),
            ("Authorization", "Bearer mycroft-secret"),
            ("Selkies-Authorization", "Bearer selkies-secret"),
            ("Proxy-Authorization", "Basic dXNlcjpwYXNz"),
            ("X-Forwarded-For", "100.64.0.2"),
            ("X-Forwarded-Proto", "https"),
            ("X-Forwarded-Host", viki_host),
            ("Forwarded", "for=100.64.0.2;proto=https"),
            ("Sec-Fetch-Site", "same-origin"),
        ]
        st, resp_hdrs, body = raw_http(
            "10.77.0.2", 3982, "GET", "/api/status", strip_probe_headers, source_ip="10.77.0.1"
        )
        assert st == 200, f"Viki echo HTTP expected 200, got {st}"
        check_security_headers(resp_hdrs, "Viki echo HTTP")
        echoed = json.loads(body.decode("utf-8"))
        for bad in stripped_names:
            assert bad not in echoed["headers"], f"HTTP upstream saw stripped header {bad}: {echoed['headers']}"
        assert echoed["headers"].get("host") == [viki_host], echoed["headers"]

        st, resp_hdrs, frames = raw_ws(
            "10.77.0.2", 3982, "/api/websockets",
            strip_probe_headers + [
                ("Connection", "Upgrade"),
                ("Upgrade", "websocket"),
                ("Origin", viki_origin),
            ],
            send_text="hello-viewer",
            source_ip="10.77.0.1",
        )
        assert st == 101, f"Viki echo WS expected 101, got {st}"
        assert "set-cookie" not in resp_hdrs, f"WS Set-Cookie leaked: {resp_hdrs}"
        assert "www-authenticate" not in resp_hdrs, f"WS WWW-Authenticate leaked: {resp_hdrs}"
        ws_meta = json.loads(frames[0][1].decode("utf-8"))
        for bad in stripped_names:
            assert bad not in ws_meta["headers"], f"WS upstream saw stripped header {bad}: {ws_meta['headers']}"
        assert frames[1][1].decode("utf-8") == "echo:hello-viewer", frames

        print(
            json.dumps(
                {
                    "status": "ok",
                    "http_deny_cases": len(http_deny_cases),
                    "ws_deny_cases": len(ws_deny_cases),
                    "stripped_headers_checked": len(stripped_names),
                }
            )
        )

    def run_guest_self_probe():
        st, hdrs, _ = raw_http(
            "10.77.0.2", 3981, "GET", "/",
            [
                ("Host", "wright-casey-browser.example.ts.net"),
                ("Tailscale-User-Login", "casey@example.test"),
                ("Tailscale-Node-Tags", ""),
                ("X-Forwarded-For", "10.77.0.1"),
            ],
        )
        assert st == 403, f"guest loopback owner probe with XFF expected 403 from remote_ip, got {st}"
        check_security_headers(hdrs, "guest loopback owner probe")
        print("guest_self_probe=403")

    def run_guest_blocked_connect(port):
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(3)
        try:
            s.connect(("10.77.0.2", int(port)))
        except ConnectionRefusedError:
            print(f"blocked_connect_{port}=ECONNREFUSED")
            return
        finally:
            s.close()
        raise AssertionError(f"expected ECONNREFUSED on guest loopback port {port}")

    mode = sys.argv[1]
    if mode == "host-sim":
        run_host_sim_suite()
    elif mode == "guest-self":
        run_guest_self_probe()
    elif mode == "guest-blocked":
        run_guest_blocked_connect(sys.argv[2])
    else:
        raise SystemExit(f"unknown mode {mode}")
  '';

  vmTest = pkgs.testers.runNixOSTest {
    name = "moot-viewer-gate";
    imports = [ vmDefaults ];

    nodes.guest =
      { config, ... }:
      {
        imports = [ ../modules/microvm-guest/moot-viewer-gate.nix ];

        networking.firewall.interfaces.veth-guest.allowedTCPPorts =
          config.modules.microvm-guest.mootViewerGate.ingressPorts;

        virtualisation = {
          cores = 2;
          memorySize = 1536;
        };

        users = {
          groups = {
            wright-casey.gid = 2101;
            wright-viki.gid = 2102;
            bystander.gid = 2200;
          };
          users = {
            wright-casey = {
              isNormalUser = true;
              uid = 2101;
              group = "wright-casey";
              createHome = true;
              linger = true;
            };
            wright-viki = {
              isNormalUser = true;
              uid = 2102;
              group = "wright-viki";
              createHome = true;
              linger = true;
            };
            bystander = {
              isNormalUser = true;
              uid = 2200;
              group = "bystander";
              createHome = true;
            };
          };
        };

        modules.microvm-guest.mootViewerGate = {
          enable = true;
          tapHostAddress = "10.77.0.1";
          guestAddress = "10.77.0.2";
          tailnet = "example.ts.net";
          members = {
            casey = {
              enable = true;
              uid = 2101;
              viewerPort = helper.viewerPortForSlot 0;
              ownerLogin = "casey@example.test";
            };
            viki = {
              enable = true;
              uid = 2102;
              viewerPort = helper.viewerPortForSlot 1;
              ownerLogin = "viki@example.test";
            };
          };
        };

        environment.systemPackages = [
          pkgs.iproute2
          pkgs.python3
          pkgs.selkies
          pkgs.su
        ];

        systemd.services = {
          viewer-selkies-casey = {
            description = "Packaged Selkies backend fixture for wright-casey";
            wantedBy = [ "multi-user.target" ];
            wants = [ "user@2101.service" ];
            after = [ "user@2101.service" ];
            environment = {
              HOME = "/home/wright-casey";
              XDG_RUNTIME_DIR = "/run/user/2101";
            };
            serviceConfig = {
              User = "wright-casey";
              Group = "wright-casey";
              UMask = "0077";
              ExecStartPre = "${pkgs.coreutils}/bin/install -d -m 0700 /run/user/2101/mycroft-browser";
              ExecStart = lib.concatStringsSep " " [
                (lib.getExe pkgs.selkies)
                "--unix-socket=/run/user/2101/mycroft-browser/selkies.sock"
                "--enable-basic-auth=false"
                "--allowed-origins=${config.modules.microvm-guest.mootViewerGate.memberViewerOrigins.casey}"
                "--frame-ancestors=none"
                "--mode=websockets"
                "--enable-dual-mode=false"
                "--wayland=true"
                "--wayland-socket-index=0"
                "--auto-gpu=false"
                "--use-cpu=true"
                "--encoder=h264enc"
                "--wm=true"
                "--wm-maximize=true"
                "--wm-decorations=false"
                "--wm-menus=false"
                "--session-switch=false"
                "--enable-resize=true"
                "--resize-min-short-side=560"
                "--audio-enabled=false"
                "--microphone-enabled=false"
                "--webcam-enabled=false"
                "--gamepad-enabled=false"
                "--enable-clipboard=false"
                "--command-enabled=false"
                "--file-transfers=none"
                "--printing-enabled=false"
                "--enable-sharing=false"
                "--pelorus=false"
                "--enable-metrics-http=false"
              ];
              Restart = "on-failure";
              RestartSec = 2;
            };
          };

          viewer-echo-viki = {
            description = "Header-inspecting HTTP and WebSocket fixture for wright-viki";
            wantedBy = [ "multi-user.target" ];
            wants = [ "user@2102.service" ];
            after = [ "user@2102.service" ];
            environment = {
              HOME = "/home/wright-viki";
              XDG_RUNTIME_DIR = "/run/user/2102";
            };
            serviceConfig = {
              User = "wright-viki";
              Group = "wright-viki";
              UMask = "0077";
              ExecStart = "${lib.getExe pkgs.python3} -I ${echoFixture} /run/user/2102/mycroft-browser/selkies.sock";
              Restart = "on-failure";
              RestartSec = 2;
            };
          };
        };
      };

    testScript = ''
      guest.start()
      guest.wait_for_unit("multi-user.target")
      guest.wait_for_unit("viewer-gate-casey.socket")
      guest.wait_for_unit("viewer-gate-viki.socket")
      guest.wait_for_unit("viewer-selkies-casey.service")
      guest.wait_for_unit("viewer-echo-viki.service")

      guest.succeed(
          "ip netns add host-sim",
          "ip link add veth-guest type veth peer name veth-host netns host-sim",
          "ip addr add 10.77.0.2/30 dev veth-guest",
          "ip link set veth-guest up",
          "ip netns exec host-sim ip link set lo up",
          "ip netns exec host-sim ip addr add 10.77.0.1/30 dev veth-host",
          "ip netns exec host-sim ip link set veth-host up",
      )

      guest.wait_until_succeeds("test -S /run/user/2101/mycroft-browser/selkies.sock")
      guest.wait_until_succeeds("test -S /run/user/2102/mycroft-browser/selkies.sock")

      guest.succeed(
          "test \"$(stat -c '%U:%G %a' /run/user/2101/mycroft-browser)\" = 'wright-casey:wright-casey 700'",
          "test \"$(stat -c '%U:%G %a' /run/user/2102/mycroft-browser)\" = 'wright-viki:wright-viki 700'",
          "python3 -c 'import os, stat; m = stat.S_IMODE(os.stat(\"/run/user/2101/mycroft-browser/selkies.sock\").st_mode); assert (m & 0o077) == 0, oct(m)'",
          "python3 -c 'import os, stat; m = stat.S_IMODE(os.stat(\"/run/user/2102/mycroft-browser/selkies.sock\").st_mode); assert (m & 0o077) == 0, oct(m)'",
      )
      guest.fail("su -s /bin/sh wright-viki -c 'test -S /run/user/2101/mycroft-browser/selkies.sock'")
      guest.fail("su -s /bin/sh wright-casey -c 'test -S /run/user/2102/mycroft-browser/selkies.sock'")

      selkies_tcp = guest.succeed("ss -tlnp | grep selkies || true").strip()
      assert selkies_tcp == "", f"selkies must not bind any TCP port: {selkies_tcp}"

      out = guest.succeed("ip netns exec host-sim python3 -I ${probeScript} host-sim")
      print(out)

      assert guest.succeed("systemctl show -p User --value viewer-gate-casey.service").strip() == "wright-casey"
      assert guest.succeed("systemctl show -p User --value viewer-gate-viki.service").strip() == "wright-viki"
      assert guest.succeed("ps -o user= -p \"$(systemctl show -p MainPID --value viewer-gate-casey.service)\"").strip() == "wright-casey"
      assert guest.succeed("ps -o user= -p \"$(systemctl show -p MainPID --value viewer-gate-viki.service)\"").strip() == "wright-viki"

      guest.succeed("su -s /bin/sh wright-viki -c 'python3 -I ${probeScript} guest-blocked 3981'")
      guest.succeed("su -s /bin/sh wright-casey -c 'python3 -I ${probeScript} guest-blocked 3982'")
      guest.succeed("su -s /bin/sh bystander -c 'python3 -I ${probeScript} guest-blocked 3981'")
      guest.succeed("su -s /bin/sh wright-casey -c 'python3 -I ${probeScript} guest-self'")
    '';
  };
in
assert assertEvalChecks;
vmTest

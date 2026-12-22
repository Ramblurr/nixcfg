{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  hostAddress = "10.77.0.1";
  guestAddress = "10.77.0.2";
  homesteadMembers = (import ../config/moot-members.nix).homestead;
  brokerMembers = (import ../config/moot-broker-members.nix).members;
  ownerLoginFor =
    id: lib.head (lib.attrNames (lib.filterAttrs (_: memberId: memberId == id) brokerMembers));
  casey = (lib.head homesteadMembers) // {
    phone = true;
    phoneBootstrap = false;
    backgroundPromptsSha256 = null;
    browser = true;
    browserViewer = true;
  };
  viki = (lib.last homesteadMembers) // {
    phone = true;
    phoneBootstrap = false;
    backgroundPromptsSha256 = null;
    browser = true;
    browserViewer = true;
  };
  alex = {
    id = "alex";
    name = "wright-alex";
    bank = "mycroft-alex";
    uid = 2103;
    proxyPort = 1059;
    t3Port = 3783;
    splitterPort = 3883;
    viewerPort = 3983;
    phoneMcpPort = 8883;
    phone = false;
    phoneBootstrap = false;
    backgroundPromptsSha256 = null;
    browser = false;
    browserViewer = false;
  };
  caseyOwnerLogin = ownerLoginFor casey.id;
  vikiOwnerLogin = ownerLoginFor viki.id;
  members = [
    casey
    viki
    alex
  ];

  mycroftServerStub = pkgs.writeShellScriptBin "mycroft-server" ''
        exec ${lib.getExe pkgs.python3} -c '
    import os, socket, time
    sock = os.environ["MYCROFT_SOCKET"]
    if os.path.exists(sock):
        os.unlink(sock)
    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    os.umask(0o177)
    s.bind(sock)
    os.chmod(sock, 0o600)
    s.listen(4)
    while True:
        time.sleep(60)
    '
  '';
  mycroftMcpStub = pkgs.writeShellScriptBin "mycroft-mcp" "exec true";

  sharedWaylandListener = pkgs.writeText "shared-wayland-listener.py" ''
    import os
    import socket
    import struct
    import sys

    sock_path, log_path = sys.argv[1], sys.argv[2]
    if os.path.exists(sock_path):
        os.unlink(sock_path)
    server = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    os.umask(0o177)
    server.bind(sock_path)
    os.chmod(sock_path, 0o600)
    server.listen(8)
    while True:
        conn, _ = server.accept()
        with conn:
            creds = conn.getsockopt(socket.SOL_SOCKET, socket.SO_PEERCRED, struct.calcsize("3i"))
            pid, uid, _ = struct.unpack("3i", creds)
            try:
                comm = open(f"/proc/{pid}/comm").read().strip()
            except OSError:
                comm = "unknown"
            with open(log_path, "a") as f:
                f.write(f"{pid} {uid} {comm}\n")
            conn.sendall(b"shared-wayland-ok\n")
  '';

  auditCgroupListeners = pkgs.writeText "audit-cgroup-listeners.py" ''
    import json
    import os
    import re
    import subprocess
    import sys

    targets = json.loads(sys.argv[1])


    def walk_cgroup_pids(cg_rel):
        cg_dir = os.path.join("/sys/fs/cgroup", cg_rel.lstrip("/"))
        assert os.path.isdir(cg_dir), f"missing cgroup dir {cg_dir}"
        pids = set()
        for root, _, files in os.walk(cg_dir):
            if "cgroup.procs" in files:
                with open(os.path.join(root, "cgroup.procs")) as f:
                    for line in f:
                        line = line.strip()
                        if line:
                            pids.add(int(line))
        return sorted(pids)


    def read_proc_info(pid):
        try:
            comm = open(f"/proc/{pid}/comm").read().strip()
        except OSError:
            comm = ""
        try:
            cmdline = open(f"/proc/{pid}/cmdline", "rb").read().replace(b"\x00", b" ").decode("utf-8", "replace").strip()
        except OSError:
            cmdline = ""
        try:
            exe = os.readlink(f"/proc/{pid}/exe")
        except OSError:
            exe = ""
        return {"pid": pid, "comm": comm, "exe": exe, "cmdline": cmdline}


    def is_firefox_proc(info):
        hay = f"{info['comm']} {info['exe']} {info['cmdline']}".lower()
        return any(tok in hay for tok in ("camoucat", "camoufox", "firefox"))


    all_cgroup_pids = {}
    summary = {}
    daemon_pids_by_uid = {}

    for item in targets:
        key = f"{item['user']}/{item['unit']}"
        pids = walk_cgroup_pids(item["cgroup"])
        assert pids, f"empty cgroup for {key}: {item['cgroup']}"
        procs = [read_proc_info(pid) for pid in pids]
        summary[key] = {
            "cgroup": item["cgroup"],
            "pid_count": len(pids),
            "comms": sorted({p["comm"] for p in procs if p["comm"]}),
            "firefox_pids": [p["pid"] for p in procs if is_firefox_proc(p)],
        }
        if item["kind"] == "daemon":
            assert any("browser-daemon" in p["cmdline"] for p in procs), f"missing browser-daemon in {key}: {procs}"
            assert summary[key]["firefox_pids"], f"no loaded Firefox/Camoucat process in {key}: {procs}"
            daemon_pids_by_uid[item["uid"]] = set(pids)
        for p in procs:
            all_cgroup_pids[p["pid"]] = (key, p)

    for entry in os.listdir("/proc"):
        if not entry.isdigit():
            continue
        pid = int(entry)
        try:
            uid = os.stat(f"/proc/{pid}").st_uid
        except OSError:
            continue
        if uid not in daemon_pids_by_uid or pid in daemon_pids_by_uid[uid]:
            continue
        info = read_proc_info(pid)
        assert not is_firefox_proc(info), f"Firefox/Camoucat process escaped daemon cgroup for uid {uid}: {info}"

    inode_owners = {}
    for pid, (unit_key, info) in all_cgroup_pids.items():
        fd_dir = f"/proc/{pid}/fd"
        try:
            fds = os.listdir(fd_dir)
        except OSError:
            continue
        for fd in fds:
            try:
                target = os.readlink(os.path.join(fd_dir, fd))
            except OSError:
                continue
            if target.startswith("socket:[") and target.endswith("]"):
                inode = target[8:-1]
                inode_owners.setdefault(inode, []).append({"unit": unit_key, "pid": pid, "comm": info["comm"], "exe": info["exe"]})

    proc_net_violations = []
    for proto in ("tcp", "tcp6", "udp", "udp6", "raw", "raw6"):
        path = f"/proc/net/{proto}"
        if not os.path.exists(path):
            continue
        with open(path) as f:
            lines = f.readlines()[1:]
        for line in lines:
            parts = line.split()
            if len(parts) < 10:
                continue
            local_addr, state, inode = parts[1], parts[3], parts[9]
            if proto.startswith("tcp") and state != "0A":
                continue
            if inode in inode_owners:
                proc_net_violations.append({
                    "proto": proto,
                    "local": local_addr,
                    "state": state,
                    "inode": inode,
                    "owners": inode_owners[inode],
                })

    ss_out = subprocess.check_output(["ss", "-Htlunp"], text=True)
    ss_violations = []
    for line in ss_out.splitlines():
        found_pids = [int(m) for m in re.findall(r"pid=(\d+)", line)]
        matched = [pid for pid in found_pids if pid in all_cgroup_pids]
        if matched:
            ss_violations.append({"line": line, "pids": matched})

    assert not proc_net_violations, f"cgroup processes opened network listeners/sockets: {json.dumps(proc_net_violations, indent=2)}"
    assert not ss_violations, f"ss -Htlunp reported cgroup listener PIDs: {json.dumps(ss_violations, indent=2)}"
    print(json.dumps({"units": summary, "checked_pid_count": len(all_cgroup_pids)}))
  '';

  proxyScript = pkgs.writeText "member-browser-proxy.py" ''
    import json
    import sys
    import threading
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
    from urllib.parse import parse_qs, urlsplit

    address, port, log_path, tag = sys.argv[1], int(sys.argv[2]), sys.argv[3], sys.argv[4]
    lock = threading.Lock()


    def record(entry):
        with lock, open(log_path, "a") as f:
            f.write(json.dumps(entry) + "\n")


    class Handler(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def reply(self, status, body, content_type="text/html; charset=utf-8", extra_headers=None):
            data = body.encode() if isinstance(body, str) else body
            self.send_response(status)
            self.send_header("Content-Type", content_type)
            self.send_header("Content-Length", str(len(data)))
            for k, v in (extra_headers or []):
                self.send_header(k, v)
            self.end_headers()
            self.wfile.write(data)

        def do_GET(self):
            parts = urlsplit(self.path)
            host = parts.hostname or self.headers.get("Host", "")
            path = parts.path
            qs = parse_qs(parts.query)
            cookie = self.headers.get("Cookie", "")
            record({"proxy": tag, "method": "GET", "host": host, "path": path, "cookie": cookie})

            if path == "/cookie":
                val = qs.get("val", ["empty"])[0]
                self.reply(
                    200,
                    f"<html><head><title>set-{val}</title></head>"
                    f"<body><h1>Set {val}</h1>"
                    f"<script>localStorage.setItem('member_val', {json.dumps(val)});</script></body></html>",
                    extra_headers=[("Set-Cookie", f"session={val}; Path=/; Max-Age=86400")],
                )
            elif path == "/check":
                self.reply(
                    200,
                    f"<html><head><title>check</title></head>"
                    f"<body><p id='cookie'>cookie={cookie}</p>"
                    f"<p id='storage'></p>"
                    f"<script>document.getElementById('storage').textContent = 'storage=' + (localStorage.getItem('member_val') || 'none');</script></body></html>",
                )
            elif path.startswith("/tab/"):
                label = path.split("/", 2)[2]
                self.reply(200, f"<html><head><title>tab-{label}</title></head><body><h1>Tab {label}</h1></body></html>")
            elif path == "/transfer":
                self.reply(
                    200,
                    "<html><head><title>transfer</title></head><body>"
                    "<a href='/download.csv' download='report.csv'>Download report</a>"
                    "<form method='POST' action='/upload' enctype='multipart/form-data'>"
                    "<input type='file' name='doc' aria-label='Upload file'>"
                    "<button type='submit'>Send</button>"
                    "</form></body></html>",
                )
            elif path == "/download.csv":
                self.reply(
                    200,
                    f"member,status\n{tag},ok\n",
                    content_type="text/csv",
                    extra_headers=[("Content-Disposition", 'attachment; filename="report.csv"')],
                )
            else:
                self.reply(200, f"<html><head><title>{tag}</title></head><body>ok</body></html>")

        def do_POST(self):
            parts = urlsplit(self.path)
            host = parts.hostname or self.headers.get("Host", "")
            length = int(self.headers.get("Content-Length", "0"))
            body = self.rfile.read(length).decode("utf-8", errors="replace")
            record({"proxy": tag, "method": "POST", "host": host, "path": parts.path, "body": body})
            self.reply(200, "<html><head><title>uploaded</title></head><body><h1>Uploaded</h1></body></html>")

        def log_message(self, *args):
            pass


    ThreadingHTTPServer((address, port), Handler).serve_forever()
  '';

  viewerProbeScript = pkgs.writeText "moot-wright-viewer-probes.py" ''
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
        s.sendall(("\r\n".join(lines) + "\r\n\r\n").encode("iso-8859-1"))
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


    def raw_ws(host, port, path, headers, expect_frames=1, source_ip=None, timeout=5):
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(timeout)
        if source_ip:
            s.bind((source_ip, 0))
        s.connect((host, port))
        key = base64.b64encode(os.urandom(16)).decode("ascii")
        lines = [f"GET {path} HTTP/1.1"]
        for k, v in headers:
            lines.append(f"{k}: {v}")
        lines.append(f"Sec-WebSocket-Key: {key}")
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

            for _ in range(expect_frames):
                frames.append(recv_frame())
        s.close()
        return status, resp_headers, frames


    def check_security_headers(resp_headers, context):
        assert resp_headers.get("content-security-policy") == ["frame-ancestors 'none'"], f"{context}: {resp_headers}"
        assert resp_headers.get("x-frame-options") == ["DENY"], f"{context}: {resp_headers}"
        assert resp_headers.get("referrer-policy") == ["no-referrer"], f"{context}: {resp_headers}"
        assert resp_headers.get("x-content-type-options") == ["nosniff"], f"{context}: {resp_headers}"
        assert resp_headers.get("cross-origin-resource-policy") == ["same-origin"], f"{context}: {resp_headers}"
        assert resp_headers.get("cross-origin-opener-policy") == ["same-origin"], f"{context}: {resp_headers}"
        assert "set-cookie" not in resp_headers, f"{context}: {resp_headers}"
        assert "www-authenticate" not in resp_headers, f"{context}: {resp_headers}"


    def verify_member(guest_ip, host_ip, port, viewer_host, owner_login):
        origin = f"https://{viewer_host}"
        st, hdrs, body = raw_http(
            guest_ip, port, "GET", "/",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "none"),
                ("Sec-Fetch-Mode", "navigate"),
                ("Sec-Fetch-Dest", "document"),
            ],
            source_ip=host_ip,
        )
        assert st == 200, f"{viewer_host} GET / expected 200, got {st}"
        assert b"selkies-core.js" in body, f"{viewer_host} HTML missing selkies-core.js"
        check_security_headers(hdrs, f"{viewer_host} GET /")

        st, hdrs, body = raw_http(
            guest_ip, port, "GET", "/api/status",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip=host_ip,
        )
        assert st == 200, f"{viewer_host} GET /api/status expected 200, got {st}"
        status_json = json.loads(body.decode("utf-8"))
        assert status_json["current_mode"] == "websockets", status_json
        assert status_json["enable_dual_mode"] is False, status_json
        assert status_json["pelorus"] is False, status_json
        check_security_headers(hdrs, f"{viewer_host} GET /api/status")

        st, hdrs, _ = raw_http(
            guest_ip, port, "GET", "/api/websockets",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip=host_ip,
        )
        assert st == 204, f"{viewer_host} GET /api/websockets probe expected 204, got {st}"
        check_security_headers(hdrs, f"{viewer_host} reconnect probe")

        st, hdrs, frames1 = raw_ws(
            guest_ip, port, "/api/websockets",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Connection", "Upgrade"),
                ("Upgrade", "websocket"),
                ("Origin", origin),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            expect_frames=1,
            source_ip=host_ip,
        )
        assert st == 101, f"{viewer_host} WS upgrade expected 101, got {st}"
        assert len(frames1) == 1 and len(frames1[0][1]) > 0, frames1
        assert "set-cookie" not in hdrs, hdrs

        st, _, _ = raw_http(
            guest_ip, port, "HEAD", "/",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip=host_ip,
        )
        assert st == 200, f"{viewer_host} reconnect HEAD / expected 200, got {st}"
        st, _, _ = raw_http(
            guest_ip, port, "GET", "/api/websockets",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            source_ip=host_ip,
        )
        assert st == 204, f"{viewer_host} reconnect GET /api/websockets expected 204, got {st}"
        st, _, frames2 = raw_ws(
            guest_ip, port, "/api/websockets",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("Connection", "keep-alive, Upgrade"),
                ("Upgrade", "websocket"),
                ("Origin", origin),
                ("Sec-Fetch-Site", "same-origin"),
            ],
            expect_frames=1,
            source_ip=host_ip,
        )
        assert st == 101, f"{viewer_host} WS reconnect expected 101, got {st}"
        assert len(frames2) == 1 and len(frames2[0][1]) > 0, frames2
        print(json.dumps({
            "member": viewer_host,
            "port": port,
            "http_root": 200,
            "http_status": 200,
            "ws_probe": 204,
            "ws_upgrade": 101,
            "ws_reconnect": 101,
            "frame1_bytes": len(frames1[0][1]),
            "frame2_bytes": len(frames2[0][1]),
        }))


    def verify_denials(guest_ip, host_ip, casey_port, viki_port, casey_host, viki_host, casey_login, viki_login):
        casey_origin = f"https://{casey_host}"
        viki_origin = f"https://{viki_host}"

        http_denials = [
            ("viki-login-on-casey", casey_port, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", viki_login)]),
            ("casey-login-on-viki", viki_port, "GET", "/", [("Host", viki_host), ("Tailscale-User-Login", casey_login)]),
            ("missing-login", casey_port, "GET", "/", [("Host", casey_host)]),
            ("empty-login", casey_port, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", "")]),
            ("tagged-node", casey_port, "GET", "/", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Tailscale-Node-Tags", "tag:moot-homestead")]),
            ("wrong-host-phone", casey_port, "GET", "/", [("Host", "wright-casey.example.ts.net"), ("Tailscale-User-Login", casey_login)]),
            ("wrong-host-port", casey_port, "GET", "/", [("Host", f"{casey_host}:443"), ("Tailscale-User-Login", casey_login)]),
            ("wrong-origin-evil", casey_port, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", "https://evil.example"), ("Sec-Fetch-Site", "same-origin")]),
            ("wrong-origin-phone", casey_port, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", "https://wright-casey.example.ts.net"), ("Sec-Fetch-Site", "same-origin")]),
            ("wrong-origin-viki", casey_port, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", viki_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("wrong-origin-slash", casey_port, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", f"{casey_origin}/"), ("Sec-Fetch-Site", "same-origin")]),
            ("wrong-origin-http", casey_port, "GET", "/api/status", [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Origin", f"http://{casey_host}"), ("Sec-Fetch-Site", "same-origin")]),
        ]
        for label, port, method, path, hdrs in http_denials:
            st, resp_hdrs, _ = raw_http(guest_ip, port, method, path, hdrs, source_ip=host_ip)
            assert st == 403, f"HTTP denial {label} expected 403, got {st}"
            check_security_headers(resp_hdrs, f"HTTP denial {label}")

        ws_denials = [
            ("ws-viki-on-casey", casey_port, [("Host", casey_host), ("Tailscale-User-Login", viki_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-casey-on-viki", viki_port, [("Host", viki_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", viki_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-missing-login", casey_port, [("Host", casey_host), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-tagged-node", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Tailscale-Node-Tags", "tag:moot-homestead"), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", casey_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-missing-origin", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-evil-origin", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", "https://evil.example"), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-phone-origin", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", "https://wright-casey.example.ts.net"), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-viki-origin-on-casey", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", viki_origin), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-slash-origin", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", f"{casey_origin}/"), ("Sec-Fetch-Site", "same-origin")]),
            ("ws-http-origin", casey_port, [("Host", casey_host), ("Tailscale-User-Login", casey_login), ("Connection", "Upgrade"), ("Upgrade", "websocket"), ("Origin", f"http://{casey_host}"), ("Sec-Fetch-Site", "same-origin")]),
        ]
        for label, port, hdrs in ws_denials:
            st, resp_hdrs, _ = raw_ws(guest_ip, port, "/api/websockets", hdrs, source_ip=host_ip)
            assert st == 403, f"WS denial {label} expected 403, got {st}"
            check_security_headers(resp_hdrs, f"WS denial {label}")

        print(json.dumps({"http_denials": len(http_denials), "ws_denials": len(ws_denials)}))


    def direct_unix_ws(sock_path, origin):
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        s.settimeout(5)
        s.connect(sock_path)
        key = base64.b64encode(os.urandom(16)).decode("ascii")
        req = (
            "GET /api/websockets HTTP/1.1\r\n"
            "Host: localhost\r\n"
            "Connection: Upgrade\r\n"
            "Upgrade: websocket\r\n"
            f"Origin: {origin}\r\n"
            "Sec-Fetch-Site: same-origin\r\n"
            f"Sec-WebSocket-Key: {key}\r\n"
            "Sec-WebSocket-Version: 13\r\n"
            "\r\n"
        ).encode("iso-8859-1")
        s.sendall(req)
        buf = b""
        while b"\r\n\r\n" not in buf:
            chunk = s.recv(4096)
            if not chunk:
                break
            buf += chunk
        s.close()
        head = buf.partition(b"\r\n\r\n")[0].decode("iso-8859-1").split("\r\n")
        print(int(head[0].split(" ", 2)[1]))


    def guest_blocked(guest_ip, port):
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(3)
        try:
            s.connect((guest_ip, int(port)))
        except ConnectionRefusedError:
            print(f"blocked_{port}=ECONNREFUSED")
            return
        finally:
            s.close()
        raise AssertionError(f"expected ECONNREFUSED connecting to {guest_ip}:{port}")


    def guest_self(guest_ip, host_ip, port, viewer_host, owner_login):
        st, hdrs, _ = raw_http(
            guest_ip, int(port), "GET", "/",
            [
                ("Host", viewer_host),
                ("Tailscale-User-Login", owner_login),
                ("Tailscale-Node-Tags", ""),
                ("X-Forwarded-For", host_ip),
            ],
        )
        assert st == 403, f"guest loopback self probe expected 403, got {st}"
        check_security_headers(hdrs, "guest loopback self probe")
        print(f"guest_self_{port}=403")


    def port_unreachable(guest_ip, host_ip, port):
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(2)
        s.bind((host_ip, 0))
        try:
            s.connect((guest_ip, int(port)))
        except (ConnectionRefusedError, TimeoutError, OSError):
            print(f"unreachable_{port}=closed")
            return
        finally:
            s.close()
        raise AssertionError(f"expected disabled viewer port {guest_ip}:{port} to reject or drop")


    cmd = sys.argv[1]
    if cmd == "verify-member":
        verify_member(sys.argv[2], sys.argv[3], int(sys.argv[4]), sys.argv[5], sys.argv[6])
    elif cmd == "verify-denials":
        verify_denials(
            sys.argv[2], sys.argv[3], int(sys.argv[4]), int(sys.argv[5]),
            sys.argv[6], sys.argv[7], sys.argv[8], sys.argv[9],
        )
    elif cmd == "direct-unix-ws":
        direct_unix_ws(sys.argv[2], sys.argv[3])
    elif cmd == "guest-blocked":
        guest_blocked(sys.argv[2], sys.argv[3])
    elif cmd == "guest-self":
        guest_self(sys.argv[2], sys.argv[3], sys.argv[4], sys.argv[5], sys.argv[6])
    elif cmd == "port-unreachable":
        port_unreachable(sys.argv[2], sys.argv[3], sys.argv[4])
    else:
        raise SystemExit(f"unknown command {cmd}")
  '';

  mootGuestShim =
    { config, lib, ... }:
    let
      vm = config.modules.microvm-guest.mootVm;
      noProxy = "localhost,127.0.0.1,::1,${vm.network.guestAddress}";
      proxyEnvFor =
        port:
        let
          proxy = "http://${vm.network.hostAddress}:${toString port}";
        in
        {
          HTTPS_PROXY = proxy;
          HTTP_PROXY = proxy;
          https_proxy = proxy;
          http_proxy = proxy;
          NO_PROXY = noProxy;
          no_proxy = noProxy;
        };
    in
    {
      options = {
        modules.microvm-guest = {
          mounts = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
          };
          mootVm = {
            enable = lib.mkOption {
              type = lib.types.bool;
              default = false;
            };
            network = {
              hostAddress = lib.mkOption {
                type = lib.types.str;
                default = hostAddress;
              };
              guestAddress = lib.mkOption {
                type = lib.types.str;
                default = guestAddress;
              };
              proxyPort = lib.mkOption {
                type = lib.types.port;
                default = 1056;
              };
              ingressPorts = lib.mkOption {
                type = lib.types.listOf lib.types.port;
                default = [ ];
              };
            };
            proxyEnvFor = lib.mkOption {
              type = lib.types.functionTo (lib.types.attrsOf lib.types.str);
              default = proxyEnvFor;
            };
          };
        };
        modules.motd.units = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
        };
        modules.users.primaryUser = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          default = {
            name = "Test Operator";
            email = "operator@example.test";
          };
        };
        microvm.vcpu = lib.mkOption {
          type = lib.types.ints.positive;
          default = 4;
        };
        repo.secrets.global = lib.mkOption {
          type = lib.types.attrs;
          default = {
            domain = {
              tailnet = "example.ts.net";
              work = "work.test";
              home = "example.test";
            };
          };
        };
      };
    };
in
pkgs.testers.runNixOSTest {
  name = "moot-wright-browser";
  node.specialArgs = { inherit inputs; };

  nodes.proxy = {
    networking.firewall.enable = false;
    networking.interfaces.eth1.ipv4.addresses = [
      {
        address = hostAddress;
        prefixLength = 30;
      }
    ];
    systemd.services = {
      proxy-casey = {
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        script = "exec ${lib.getExe pkgs.python3} ${proxyScript} ${hostAddress} ${toString casey.proxyPort} /run/proxy-casey.jsonl casey";
      };
      proxy-viki = {
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        script = "exec ${lib.getExe pkgs.python3} ${proxyScript} ${hostAddress} ${toString viki.proxyPort} /run/proxy-viki.jsonl viki";
      };
      direct-echo = {
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        script = "exec ${lib.getExe pkgs.socat} TCP-LISTEN:8080,bind=${hostAddress},fork,reuseaddr SYSTEM:'echo direct'";
      };
    };
  };

  nodes.guest =
    { config, ... }:
    {
      imports = [
        mootGuestShim
        ../modules/microvm-guest/moot-viewer-gate.nix
        ../modules/microvm-guest/moot-wright.nix
      ];
      networking.interfaces.eth1.ipv4.addresses = [
        {
          address = guestAddress;
          prefixLength = 30;
        }
      ];
      networking.firewall.interfaces.eth1.allowedTCPPorts =
        config.modules.microvm-guest.mootVm.network.ingressPorts;
      environment.systemPackages = [
        pkgs.curl
        pkgs.socat
      ];
      modules.microvm-guest.mootWright = {
        enable = true;
        enableBaseWright = false;
        name = "homestead";
        inherit members;
        phone.mycroft = {
          serverPackage = mycroftServerStub;
          mcpPackage = mycroftMcpStub;
        };
      };
      specialisation = {
        casey-viewer-disabled.configuration = {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            (casey // { browserViewer = false; })
            viki
            alex
          ];
        };
        casey-browser-disabled.configuration = {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            (
              casey
              // {
                browser = false;
                browserViewer = false;
              }
            )
            viki
            alex
          ];
        };
      };
      virtualisation = {
        cores = 4;
        memorySize = 4096;
      };
    };

  testScript = ''
    import base64
    import json
    import re
    import shlex

    host_addr = "${hostAddress}"
    guest_addr = "${guestAddress}"
    casey = json.loads('${builtins.toJSON casey}')
    viki = json.loads('${builtins.toJSON viki}')
    alex = json.loads('${builtins.toJSON alex}')
    enabled = [casey, viki]
    owner_logins = {
        casey["id"]: "${caseyOwnerLogin}",
        viki["id"]: "${vikiOwnerLogin}",
    }
    viewer_hosts = {
        m["id"]: f"{m['name']}-browser.example.ts.net"
        for m in enabled
    }
    viewer_origins = {
        m["id"]: f"https://{viewer_hosts[m['id']]}"
        for m in enabled
    }
    viewer_urls = {
        m["id"]: f"{viewer_origins[m['id']]}/"
        for m in enabled
    }


    def as_login(user, cmd):
        return f"runuser -l {user} -c {shlex.quote(cmd)}"


    def display_unit(m):
        return f"mycroft-browser-display-{m['id']}.service"


    def daemon_unit(m):
        return f"mycroft-browser-{m['id']}.service"


    def gate_unit(m):
        return f"viewer-gate-{m['id']}"


    def direct_unix_ws(m, origin):
        sock = f"/run/user/{m['uid']}/mycroft-browser/selkies.sock"
        return guest.succeed(as_login(
            m["name"],
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} direct-unix-ws {shlex.quote(sock)} {shlex.quote(origin)}",
        )).strip()


    def proxy_log(tag):
        raw = proxy.succeed(f"cat /run/proxy-{tag}.jsonl 2>/dev/null || true")
        return [json.loads(line) for line in raw.splitlines() if line.strip()]


    def ref_for(snap, role, name):
        m = re.search(rf'- {role} "{re.escape(name)}"[^\n]*\[ref=((?:f\d+)?e\d+)\]', snap)
        assert m, f'missing {role} "{name}" in:\n{snap}'
        return "@" + m[1]


    def probe_shared_wayland(m):
        user, uid = m["name"], m["uid"]
        sock = f"/run/user/{uid}/wayland-1"
        inode = guest.succeed(f"stat -c '%i' {sock}").strip()
        reply = guest.succeed(as_login(user, f"socat -T2 - UNIX-CONNECT:{sock} </dev/null")).strip()
        assert reply == "shared-wayland-ok", f"unexpected reply from shared {sock}: {reply!r}"
        return inode


    def audit_loaded_cgroups():
        targets = []
        for m in enabled:
            user, uid = m["name"], m["uid"]
            for kind, unit in [("display", display_unit(m)), ("daemon", daemon_unit(m))]:
                cg = guest.succeed(as_login(user, f"systemctl --user show -P ControlGroup {unit}")).strip()
                assert cg, f"empty ControlGroup for {user}/{unit}"
                targets.append({"user": user, "uid": uid, "unit": unit, "kind": kind, "cgroup": cg})
        result = json.loads(guest.succeed(f"${lib.getExe pkgs.python3} ${auditCgroupListeners} {shlex.quote(json.dumps(targets))}"))
        guest.log(f"cgroup listener audit: {json.dumps(result, sort_keys=True)}")
        return result


    proxy.start()
    guest.start()
    proxy.wait_for_unit("proxy-casey.service")
    proxy.wait_for_unit("proxy-viki.service")
    proxy.wait_for_unit("direct-echo.service")
    guest.wait_for_unit("multi-user.target")

    with subtest("enabled members run CPU-only Wayland Selkies and browser-daemon under their own UID; disabled member gets none"):
        for m in enabled:
            user = m["name"]
            uid = m["uid"]
            disp = display_unit(m)
            daem = daemon_unit(m)
            guest.wait_until_succeeds(as_login(user, f"systemctl --user is-active {disp}"), timeout=120)
            guest.wait_until_succeeds(as_login(user, f"systemctl --user is-active {daem}"), timeout=120)
            display_pid = guest.succeed(as_login(user, f"systemctl --user show -P MainPID {disp}")).strip()
            daemon_pid = guest.succeed(as_login(user, f"systemctl --user show -P MainPID {daem}")).strip()
            assert int(display_pid) > 0 and int(daemon_pid) > 0, (display_pid, daemon_pid)
            assert guest.succeed(f"stat -c %u /proc/{display_pid}").strip() == str(uid)
            assert guest.succeed(f"stat -c %u /proc/{daemon_pid}").strip() == str(uid)
            display_log = guest.succeed(as_login(user, f"journalctl --user -u {disp} --no-pager"))
            assert "Renderer: software (Pixman)" in display_log, display_log
            assert f"unix:///run/user/{uid}/mycroft-browser/selkies.sock" in display_log, display_log
            guest.fail(f"ls -l /proc/{display_pid}/fd | grep -q /dev/dri")

            display_env = guest.succeed(f"tr '\\0' '\\n' < /proc/{display_pid}/environ").splitlines()
            assert f"XDG_RUNTIME_DIR=/run/user/{uid}/mycroft-browser/wayland" in display_env, display_env
            assert f"SELKIES_ALLOWED_ORIGINS={viewer_origins[m['id']]}" in display_env, display_env
            assert not any(e.startswith("MYCROFT_BROWSER_VIEWER_URL=") for e in display_env), display_env

            daemon_env = guest.succeed(f"tr '\\0' '\\n' < /proc/{daemon_pid}/environ").splitlines()
            for want in [
                f"HTTPS_PROXY=http://{host_addr}:{m['proxyPort']}",
                f"HTTP_PROXY=http://{host_addr}:{m['proxyPort']}",
                f"XDG_RUNTIME_DIR=/run/user/{uid}/mycroft-browser/wayland",
                "WAYLAND_DISPLAY=wayland-1",
                "MOZ_ENABLE_WAYLAND=1",
                "GDK_BACKEND=wayland",
                "XDG_SESSION_TYPE=wayland",
                "CAMOUCAT_TELEMETRY=0",
                f"MYCROFT_BROWSER_STATE_DIR=/home/{user}/.local/state/mycroft-browser",
                f"MYCROFT_BROWSER_RUNTIME_DIR=/run/user/{uid}/mycroft-browser",
                f"MYCROFT_BROWSER_WORKSPACE_DIR=/home/{user}/mycroft/{m['id']}/workspace",
            ]:
                assert want in daemon_env, f"{want} missing from {daemon_env}"
            for forbidden in ["SWAMP_API_KEY", "MYCROFT_PHONE_TOKEN_FILE", "MISTRAL_API_KEY", "SELKIES_ALLOWED_ORIGINS", "MYCROFT_BROWSER_VIEWER_URL"]:
                assert not any(e.startswith(f"{forbidden}=") for e in daemon_env), f"{forbidden} leaked to browser-daemon"

            guest.wait_for_unit(f"mycroft-server-{m['id']}.service")
            mycroft_pid = guest.succeed(f"systemctl show -P MainPID mycroft-server-{m['id']}.service").strip()
            mycroft_env = guest.succeed(f"tr '\\0' '\\n' < /proc/{mycroft_pid}/environ").splitlines()
            assert f"MYCROFT_BROWSER_VIEWER_URL={viewer_urls[m['id']]}" in mycroft_env, mycroft_env
            assert not any(e.startswith("SELKIES_ALLOWED_ORIGINS=") for e in mycroft_env), mycroft_env

            guest.succeed(as_login(user, "command -v browser"))
            login_env = guest.succeed(as_login(user, "env")).splitlines()
            assert f"MYCROFT_BROWSER_WORKSPACE_DIR=/home/{user}/mycroft/{m['id']}/workspace" in login_env
            assert not any(e.startswith(("SELKIES_ALLOWED_ORIGINS=", "MYCROFT_BROWSER_VIEWER_URL=")) for e in login_env), login_env
            t3_pid = guest.succeed(f"systemctl show -P MainPID t3-{user}.service").strip()
            t3_env = guest.succeed(f"tr '\\0' '\\n' < /proc/{t3_pid}/environ").splitlines()
            assert f"MYCROFT_BROWSER_RUNTIME_DIR=/run/user/{uid}/mycroft-browser" in t3_env
            assert not any(e.startswith(("SELKIES_ALLOWED_ORIGINS=", "MYCROFT_BROWSER_VIEWER_URL=")) for e in t3_env), t3_env
            t3_path = next(e.split("=", 1)[1] for e in t3_env if e.startswith("PATH="))
            assert "mycroft-browser" in t3_path, t3_path

        alex_user = alex["name"]
        alex_uid = alex["uid"]
        guest.wait_for_unit(f"user@{alex_uid}.service")
        guest.fail(as_login(alex_user, f"systemctl --user cat {display_unit(alex)}"))
        guest.fail(as_login(alex_user, f"systemctl --user cat {daemon_unit(alex)}"))
        for m in enabled:
            for unit in [display_unit(m), daemon_unit(m)]:
                guest.fail(as_login(alex_user, f"systemctl --user is-active {unit}"))
                assert "ConditionResult=no" in guest.succeed(as_login(alex_user, f"systemctl --user show -p ConditionResult {unit}"))
        guest.fail(as_login(alex_user, "command -v browser"))
        assert "MYCROFT_BROWSER_" not in guest.succeed(as_login(alex_user, "env"))
        guest.succeed(f"! test -e /etc/moot-wright/{alex_user}-browser.env")
        guest.succeed(f"! test -e /home/{alex_user}/.local/state/mycroft-browser")
        guest.succeed(f"! test -e /run/user/{alex_uid}/mycroft-browser")

    with subtest("private Wayland runtime preserves a preexisting same-UID listener at shared wayland-1"):
        c_user, c_uid = casey["name"], casey["uid"]
        c_disp, c_daem = display_unit(casey), daemon_unit(casey)
        shared_sock = f"/run/user/{c_uid}/wayland-1"
        shared_log = f"/run/user/{c_uid}/unrelated-wayland.log"
        guest.succeed(f"! test -e {shared_sock}")

        guest.succeed(as_login(c_user, f"systemctl --user stop {c_disp}"))
        guest.fail(as_login(c_user, f"systemctl --user is-active {c_daem}"))
        guest.succeed(as_login(
            c_user,
            f"systemd-run --user --unit=unrelated-wayland-listener ${lib.getExe pkgs.python3} ${sharedWaylandListener} {shared_sock} {shared_log}",
        ))
        guest.wait_until_succeeds(f"test -S {shared_sock}", timeout=30)
        shared_wayland_inode = probe_shared_wayland(casey)

        guest.succeed(as_login(c_user, f"systemctl --user start {c_disp}"))
        guest.wait_until_succeeds(as_login(c_user, f"systemctl --user is-active {c_daem}"), timeout=120)
        assert probe_shared_wayland(casey) == shared_wayland_inode, "start replaced shared wayland-1"

        guest.succeed(as_login(c_user, f"systemctl --user restart {c_disp}"))
        guest.wait_until_succeeds(as_login(c_user, f"systemctl --user is-active {c_daem}"), timeout=120)
        assert probe_shared_wayland(casey) == shared_wayland_inode, "restart replaced shared wayland-1"

    with subtest("socket and profile permissions isolate members from each other"):
        for m in enabled:
            user, uid = m["name"], m["uid"]
            assert guest.succeed(f"stat -c '%U %a' /home/{user}").strip() == f"{user} 700"
            assert guest.succeed(f"stat -c '%U %a' /home/{user}/.local/state/mycroft-browser").strip() == f"{user} 700"
            assert guest.succeed(f"stat -c '%U %a' /home/{user}/.local/state/mycroft-browser/identity.json").strip() == f"{user} 600"
            assert guest.succeed(f"stat -c '%U %a' /run/user/{uid}/mycroft-browser").strip() == f"{user} 700"
            assert guest.succeed(f"stat -c '%U %a' /run/user/{uid}/mycroft-browser/wayland").strip() == f"{user} 700"
            assert guest.succeed(f"stat -c '%U %a %F' /run/user/{uid}/mycroft-browser/browser.sock").strip() == f"{user} 600 socket"
            assert guest.succeed(f"stat -c '%U %a %F' /run/user/{uid}/mycroft-browser/selkies.sock").strip() == f"{user} 600 socket"
            assert guest.succeed(f"stat -c '%U %a %F' /run/user/{uid}/mycroft-browser/wayland/wayland-1").strip() == f"{user} 600 socket"

            headers = guest.succeed(as_login(user, f"curl -s -D - -o /dev/null --unix-socket /run/user/{uid}/mycroft-browser/selkies.sock http://localhost/"))
            assert "HTTP/1.1 200 OK" in headers, headers
            assert "content-security-policy: frame-ancestors 'none'" in headers.lower(), headers
            ws_key = base64.b64encode(b"0123456789abcdef").decode()
            ws_cross = guest.succeed(as_login(user, (
                f"curl -s -o /dev/null -w '%{{http_code}}' --unix-socket /run/user/{uid}/mycroft-browser/selkies.sock "
                "-H 'Connection: Upgrade' -H 'Upgrade: websocket' -H 'Sec-WebSocket-Version: 13' "
                f"-H 'Sec-WebSocket-Key: {ws_key}' -H 'Origin: https://evil.example' "
                "http://localhost/websockets"
            ))).strip()
            assert ws_cross == "403", f"expected 403 for cross-origin websocket, got {ws_cross}"
            assert direct_unix_ws(m, viewer_origins[m["id"]]) == "101", f"real Selkies rejected exact SELKIES_ALLOWED_ORIGINS for {user}"
            assert direct_unix_ws(m, viewer_urls[m["id"]]) == "403", f"real Selkies accepted trailing-slash origin for {user}"
            other_origin = viewer_origins[viki["id"] if m["id"] == casey["id"] else casey["id"]]
            assert direct_unix_ws(m, other_origin) == "403", f"real Selkies accepted sibling member origin for {user}"

        for attacker in [casey, viki, alex]:
            for victim in enabled:
                if attacker["id"] == victim["id"]:
                    continue
                v_user, v_uid = victim["name"], victim["uid"]
                a_user = attacker["name"]
                guest.fail(as_login(a_user, f"ls /home/{v_user}/.local/state/mycroft-browser"))
                guest.fail(as_login(a_user, f"ls /run/user/{v_uid}/mycroft-browser"))
                guest.fail(as_login(a_user, f"ls /run/user/{v_uid}/mycroft-browser/wayland"))
                guest.fail(as_login(a_user, f"curl -sf --unix-socket /run/user/{v_uid}/mycroft-browser/selkies.sock http://localhost/"))
                guest.fail(as_login(a_user, f"socat -T2 - UNIX-CONNECT:/run/user/{v_uid}/mycroft-browser/browser.sock </dev/null"))
                guest.fail(as_login(a_user, f"socat -T2 - UNIX-CONNECT:/run/user/{v_uid}/mycroft-browser/wayland/wayland-1 </dev/null"))
                if attacker["browser"]:
                    guest.fail(as_login(a_user, f"MYCROFT_BROWSER_RUNTIME_DIR=/run/user/{v_uid}/mycroft-browser browser tab list"))

    with subtest("both enabled members browse simultaneously through their own member proxy only"):
        for m in enabled:
            guest.fail(as_login(m["name"], f"socat -T1 - TCP:{host_addr}:8080,connect-timeout=1 </dev/null"))

        out_c = guest.succeed(as_login(casey["name"], "browser open http://casey-app.invalid/cookie?val=casey-42"))
        assert "set-casey-42" in out_c, out_c
        out_v = guest.succeed(as_login(viki["name"], "browser open http://viki-app.invalid/cookie?val=viki-99"))
        assert "set-viki-99" in out_v, out_v

        casey_hosts = {entry["host"] for entry in proxy_log("casey")}
        viki_hosts = {entry["host"] for entry in proxy_log("viki")}
        assert "casey-app.invalid" in casey_hosts and "viki-app.invalid" not in casey_hosts, casey_hosts
        assert "viki-app.invalid" in viki_hosts and "casey-app.invalid" not in viki_hosts, viki_hosts

        shared_hits = guest.succeed(f"cat /run/user/{casey['uid']}/unrelated-wayland.log").splitlines()
        assert shared_hits and all(line.split()[2] == "socat" for line in shared_hits), f"browser or display connected to shared wayland-1: {shared_hits}"

    with subtest("no network control listeners exist across display and daemon cgroups after both Firefox instances load"):
        audit = audit_loaded_cgroups()
        for m in enabled:
            daem_key = f"{m['name']}/{daemon_unit(m)}"
            disp_key = f"{m['name']}/{display_unit(m)}"
            assert audit["units"][disp_key]["pid_count"] > 0, audit
            assert audit["units"][daem_key]["firefox_pids"], audit

        guest.wait_for_unit("phone-splitter-casey.socket")
        guest.wait_for_unit("mycroft-server-casey.service")
        splitter_exec = guest.succeed("systemctl show -P ExecStart phone-splitter-casey.service")
        assert "selkies" not in splitter_exec, splitter_exec
        match = re.search(r"--config\s+(\S+)", splitter_exec)
        assert match is not None, splitter_exec
        caddyfile = match.group(1)
        caddy_text = guest.succeed(f"cat {shlex.quote(caddyfile)}")
        assert "selkies" not in caddy_text and "/mycroft/*" in caddy_text, caddy_text

    with subtest("real display user units, default selkies.sock and viewer gates serve owner HTTP 200, WS 101 + reconnect and deny wrong identity, Origin and cross-member access"):
        for m in enabled:
            guest.wait_for_unit(f"{gate_unit(m)}.socket")
            out = proxy.succeed(
                f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} verify-member "
                f"{guest_addr} {host_addr} {m['viewerPort']} {viewer_hosts[m['id']]} {shlex.quote(owner_logins[m['id']])}"
            )
            guest.log(f"viewer gate positive ({m['id']}): {out.strip()}")
            assert guest.succeed(f"systemctl show -P User {gate_unit(m)}.service").strip() == m["name"]
            gate_pid = guest.succeed(f"systemctl show -P MainPID {gate_unit(m)}.service").strip()
            assert int(gate_pid) > 0 and guest.succeed(f"stat -c %u /proc/{gate_pid}").strip() == str(m["uid"])

        denials_out = proxy.succeed(
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} verify-denials "
            f"{guest_addr} {host_addr} {casey['viewerPort']} {viki['viewerPort']} "
            f"{viewer_hosts[casey['id']]} {viewer_hosts[viki['id']]} "
            f"{shlex.quote(owner_logins[casey['id']])} {shlex.quote(owner_logins[viki['id']])}"
        )
        guest.log(f"viewer gate denials: {denials_out.strip()}")

        guest.succeed(as_login(viki["name"], f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} guest-blocked {guest_addr} {casey['viewerPort']}"))
        guest.succeed(as_login(casey["name"], f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} guest-blocked {guest_addr} {viki['viewerPort']}"))
        guest.succeed(as_login(alex["name"], f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} guest-blocked {guest_addr} {casey['viewerPort']}"))
        guest.succeed(as_login(alex["name"], f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} guest-blocked {guest_addr} {viki['viewerPort']}"))
        guest.succeed(as_login(
            casey["name"],
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} guest-self {guest_addr} {host_addr} {casey['viewerPort']} {viewer_hosts[casey['id']]} {shlex.quote(owner_logins[casey['id']])}",
        ))
        guest.succeed(as_login(
            viki["name"],
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} guest-self {guest_addr} {host_addr} {viki['viewerPort']} {viewer_hosts[viki['id']]} {shlex.quote(owner_logins[viki['id']])}",
        ))

    with subtest("T3 thread sessions isolate tab selections and member workspace transfers stay confined"):
        c_user = casey["name"]
        guest.succeed(as_login(c_user, "T3CODE_THREAD_ID=thread-a browser open http://casey-app.invalid/tab/alpha"))
        guest.succeed(as_login(c_user, "T3CODE_THREAD_ID=thread-b browser open http://casey-app.invalid/tab/beta"))
        assert guest.succeed(as_login(c_user, "T3CODE_THREAD_ID=thread-a browser get title")).strip() == "tab-alpha"
        assert guest.succeed(as_login(c_user, "T3CODE_THREAD_ID=thread-b browser get title")).strip() == "tab-beta"

        ws = f"/home/{c_user}/mycroft/{casey['id']}/workspace"
        guest.succeed(as_login(c_user, f"mkdir -p {ws} && printf 'workspace-upload-payload' > {ws}/upload.txt"))
        guest.succeed(as_login(c_user, f"cd {ws} && browser open http://casey-app.invalid/transfer"))
        snap = guest.succeed(as_login(c_user, f"cd {ws} && browser snapshot"))
        dl_ref = ref_for(snap, "link", "Download report")
        up_ref = ref_for(snap, "button", "Upload file")
        send_ref = ref_for(snap, "button", "Send")

        dl = json.loads(guest.succeed(as_login(c_user, f"cd {ws} && browser --json download {dl_ref} report.csv")))
        assert dl["success"], dl
        assert guest.succeed(f"stat -c '%U %a' {ws}/report.csv").strip() == f"{c_user} 600"
        assert guest.succeed(f"cat {ws}/report.csv") == "member,status\ncasey,ok\n"
        guest.fail(as_login(c_user, f"cd {ws} && browser download {dl_ref} ../escape.csv"))

        guest.succeed(as_login(c_user, f"cd {ws} && browser upload {up_ref} upload.txt"))
        guest.succeed(as_login(c_user, f"cd {ws} && browser click {send_ref}"))
        guest.succeed(as_login(c_user, f"cd {ws} && browser wait --url '**/upload'"))
        uploads = [entry for entry in proxy_log("casey") if entry["method"] == "POST" and entry["path"] == "/upload"]
        assert len(uploads) == 1 and "workspace-upload-payload" in uploads[0]["body"], uploads

    with subtest("disabling Casey viewer or browser via NixOS generation switch stops Casey cleanly without disturbing Viki and re-enabling retains Casey's profile"):
        c_user, c_uid = casey["name"], casey["uid"]
        v_user, v_uid = viki["name"], viki["uid"]
        c_disp, c_daem = display_unit(casey), daemon_unit(casey)
        v_disp, v_daem = display_unit(viki), daemon_unit(viki)

        enabled_gen = guest.succeed("readlink -f /run/booted-system").strip()
        viewer_disabled_gen = guest.succeed(f"readlink -f {shlex.quote(enabled_gen)}/specialisation/casey-viewer-disabled").strip()
        disabled_gen = guest.succeed(f"readlink -f {shlex.quote(enabled_gen)}/specialisation/casey-browser-disabled").strip()
        assert len({enabled_gen, viewer_disabled_gen, disabled_gen}) == 3

        identity_before = guest.succeed(f"cat /home/{c_user}/.local/state/mycroft-browser/identity.json")
        casey_display_pid_before = guest.succeed(as_login(c_user, f"systemctl --user show -P MainPID {c_disp}")).strip()
        casey_mycroft_pid_before = guest.succeed("systemctl show -P MainPID mycroft-server-casey.service").strip()
        viki_display_pid = guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_disp}")).strip()
        viki_daemon_pid = guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_daem}")).strip()
        viki_mycroft_pid = guest.succeed("systemctl show -P MainPID mycroft-server-viki.service").strip()
        viki_gate_pid = guest.succeed(f"systemctl show -P MainPID {gate_unit(viki)}.service").strip()
        viki_firefox_pids_before = audit_loaded_cgroups()["units"][f"{v_user}/{v_daem}"]["firefox_pids"]
        viki_socket_inodes = guest.succeed(
            f"stat -c '%i' /run/user/{v_uid}/mycroft-browser/selkies.sock /run/user/{v_uid}/mycroft-browser/browser.sock /run/user/{v_uid}/mycroft-browser/wayland/wayland-1"
        ).splitlines()

        guest.succeed(f"{shlex.quote(viewer_disabled_gen)}/bin/switch-to-configuration test", timeout=180)
        assert guest.succeed("readlink -f /run/current-system").strip() == viewer_disabled_gen
        guest.fail(f"systemctl is-active {gate_unit(casey)}.socket")
        guest.fail(f"systemctl is-active {gate_unit(casey)}.service")
        proxy.succeed(f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} port-unreachable {guest_addr} {host_addr} {casey['viewerPort']}")
        guest.wait_until_succeeds(as_login(c_user, f"systemctl --user is-active {c_disp}"), timeout=120)
        guest.wait_until_succeeds(as_login(c_user, f"systemctl --user is-active {c_daem}"), timeout=120)
        casey_display_pid_noviewer = guest.succeed(as_login(c_user, f"systemctl --user show -P MainPID {c_disp}")).strip()
        assert casey_display_pid_noviewer != casey_display_pid_before, "disabling browserViewer did not restart Casey display unit"
        casey_display_env_noviewer = guest.succeed(f"tr '\\0' '\\n' < /proc/{casey_display_pid_noviewer}/environ").splitlines()
        assert not any(e.startswith("SELKIES_ALLOWED_ORIGINS=") for e in casey_display_env_noviewer), casey_display_env_noviewer
        assert direct_unix_ws(casey, viewer_origins[casey["id"]]) == "403", "Selkies still allowed viewer origin after browserViewer disable"
        casey_mycroft_pid_noviewer = guest.succeed("systemctl show -P MainPID mycroft-server-casey.service").strip()
        assert casey_mycroft_pid_noviewer != casey_mycroft_pid_before, "disabling browserViewer did not restart mycroft-server-casey"
        casey_mycroft_env_noviewer = guest.succeed(f"tr '\\0' '\\n' < /proc/{casey_mycroft_pid_noviewer}/environ").splitlines()
        assert not any(e.startswith("MYCROFT_BROWSER_VIEWER_URL=") for e in casey_mycroft_env_noviewer), casey_mycroft_env_noviewer
        assert guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_disp}")).strip() == viki_display_pid
        assert guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_daem}")).strip() == viki_daemon_pid
        assert guest.succeed("systemctl show -P MainPID mycroft-server-viki.service").strip() == viki_mycroft_pid
        assert guest.succeed(f"systemctl show -P MainPID {gate_unit(viki)}.service").strip() == viki_gate_pid
        proxy.succeed(
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} verify-member "
            f"{guest_addr} {host_addr} {viki['viewerPort']} {viewer_hosts[viki['id']]} {shlex.quote(owner_logins[viki['id']])}"
        )

        guest.succeed(f"{shlex.quote(disabled_gen)}/bin/switch-to-configuration test", timeout=180)
        assert guest.succeed("readlink -f /run/current-system").strip() == disabled_gen

        for unit in [c_disp, c_daem]:
            guest.fail(as_login(c_user, f"systemctl --user is-active {unit}"))
            guest.fail(as_login(c_user, f"systemctl --user cat {unit}"))
        guest.fail(f"systemctl is-active {gate_unit(casey)}.socket")
        guest.fail(f"systemctl is-active {gate_unit(casey)}.service")
        guest.fail(f"pgrep -u {c_uid} -f 'selkies|browser-daemon|camoucat|camoufox|firefox'")
        guest.succeed(f"! test -e /run/user/{c_uid}/mycroft-browser/selkies.sock")
        guest.succeed(f"! test -e /run/user/{c_uid}/mycroft-browser/browser.sock")
        guest.succeed(f"! test -e /run/user/{c_uid}/mycroft-browser/wayland/wayland-1")
        assert guest.succeed(f"find /run/user/{c_uid}/mycroft-browser -type s 2>/dev/null || true").strip() == ""
        guest.succeed(f"! test -e /etc/moot-wright/{c_user}-browser.env")
        guest.fail(as_login(c_user, "command -v browser"))
        assert "MYCROFT_BROWSER_" not in guest.succeed(as_login(c_user, "env"))
        assert probe_shared_wayland(casey) == shared_wayland_inode, "disable generation broke shared wayland-1"
        assert guest.succeed(f"cat /home/{c_user}/.local/state/mycroft-browser/identity.json") == identity_before
        guest.succeed(f"test -d /home/{c_user}/.local/state/mycroft-browser/profile")
        guest.succeed("systemctl is-active phone-splitter-casey.socket")
        guest.succeed("systemctl is-active mycroft-server-casey.service")

        assert guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_disp}")).strip() == viki_display_pid
        assert guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_daem}")).strip() == viki_daemon_pid
        assert guest.succeed("systemctl show -P MainPID mycroft-server-viki.service").strip() == viki_mycroft_pid
        assert guest.succeed(f"systemctl show -P MainPID {gate_unit(viki)}.service").strip() == viki_gate_pid
        viki_sockets_during = guest.succeed(
            f"stat -c '%i' /run/user/{v_uid}/mycroft-browser/selkies.sock /run/user/{v_uid}/mycroft-browser/browser.sock /run/user/{v_uid}/mycroft-browser/wayland/wayland-1"
        ).splitlines()
        assert viki_sockets_during == viki_socket_inodes, (viki_sockets_during, viki_socket_inodes)
        guest.succeed(as_login(v_user, "browser open http://viki-app.invalid/check"))
        v_check = guest.succeed(as_login(v_user, "browser snapshot"))
        assert "cookie=session=viki-99" in v_check and "storage=viki-99" in v_check, v_check
        proxy.succeed(
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} verify-member "
            f"{guest_addr} {host_addr} {viki['viewerPort']} {viewer_hosts[viki['id']]} {shlex.quote(owner_logins[viki['id']])}"
        )

        guest.succeed(f"{shlex.quote(enabled_gen)}/bin/switch-to-configuration test", timeout=180)
        assert guest.succeed("readlink -f /run/current-system").strip() == enabled_gen
        guest.wait_until_succeeds(as_login(c_user, f"systemctl --user is-active {c_disp}"), timeout=120)
        guest.wait_until_succeeds(as_login(c_user, f"systemctl --user is-active {c_daem}"), timeout=120)
        guest.wait_for_unit(f"{gate_unit(casey)}.socket")
        assert guest.succeed(f"stat -c '%U %a %F' /run/user/{c_uid}/mycroft-browser/selkies.sock").strip() == f"{c_user} 600 socket"
        assert guest.succeed(f"stat -c '%U %a %F' /run/user/{c_uid}/mycroft-browser/browser.sock").strip() == f"{c_user} 600 socket"
        assert guest.succeed(f"stat -c '%U %a %F' /run/user/{c_uid}/mycroft-browser/wayland/wayland-1").strip() == f"{c_user} 600 socket"
        assert probe_shared_wayland(casey) == shared_wayland_inode, "re-enable generation broke shared wayland-1"
        assert guest.succeed(f"cat /home/{c_user}/.local/state/mycroft-browser/identity.json") == identity_before
        casey_mycroft_pid_after = guest.succeed("systemctl show -P MainPID mycroft-server-casey.service").strip()
        casey_mycroft_env_after = guest.succeed(f"tr '\\0' '\\n' < /proc/{casey_mycroft_pid_after}/environ").splitlines()
        assert f"MYCROFT_BROWSER_VIEWER_URL={viewer_urls[casey['id']]}" in casey_mycroft_env_after, casey_mycroft_env_after
        proxy.succeed(
            f"${lib.getExe pkgs.python3} -I ${viewerProbeScript} verify-member "
            f"{guest_addr} {host_addr} {casey['viewerPort']} {viewer_hosts[casey['id']]} {shlex.quote(owner_logins[casey['id']])}"
        )

        guest.succeed(as_login(c_user, "browser open http://casey-app.invalid/check"))
        c_snap = guest.succeed(as_login(c_user, "browser snapshot"))
        assert "cookie=session=casey-42" in c_snap and "storage=casey-42" in c_snap, c_snap

        casey_display_pid = guest.succeed(as_login(c_user, f"systemctl --user show -P MainPID {c_disp}")).strip()
        casey_daemon_pid = guest.succeed(as_login(c_user, f"systemctl --user show -P MainPID {c_daem}")).strip()
        guest.succeed(as_login(c_user, f"systemctl --user restart {c_daem}"))
        assert guest.succeed(as_login(c_user, f"systemctl --user show -P MainPID {c_disp}")).strip() == casey_display_pid
        assert guest.succeed(as_login(c_user, f"systemctl --user show -P MainPID {c_daem}")).strip() != casey_daemon_pid
        guest.succeed(as_login(c_user, "browser open http://casey-app.invalid/check"))
        c_snap2 = guest.succeed(as_login(c_user, "browser snapshot"))
        assert "cookie=session=casey-42" in c_snap2 and "storage=casey-42" in c_snap2, c_snap2

        assert guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_disp}")).strip() == viki_display_pid
        assert guest.succeed(as_login(v_user, f"systemctl --user show -P MainPID {v_daem}")).strip() == viki_daemon_pid
        assert guest.succeed("systemctl show -P MainPID mycroft-server-viki.service").strip() == viki_mycroft_pid
        assert guest.succeed(f"systemctl show -P MainPID {gate_unit(viki)}.service").strip() == viki_gate_pid
        audit_after = audit_loaded_cgroups()
        assert audit_after["units"][f"{v_user}/{v_daem}"]["firefox_pids"] == viki_firefox_pids_before, (
            audit_after["units"][f"{v_user}/{v_daem}"]["firefox_pids"],
            viki_firefox_pids_before,
        )
        viki_sockets_after = guest.succeed(
            f"stat -c '%i' /run/user/{v_uid}/mycroft-browser/selkies.sock /run/user/{v_uid}/mycroft-browser/browser.sock /run/user/{v_uid}/mycroft-browser/wayland/wayland-1"
        ).splitlines()
        assert viki_sockets_after == viki_socket_inodes, (viki_sockets_after, viki_socket_inodes)
        guest.succeed(as_login(v_user, "browser open http://casey-app.invalid/check"))
        v_snap = guest.succeed(as_login(v_user, "browser snapshot"))
        assert "casey-42" not in v_snap and "storage=none" in v_snap, v_snap
        shared_hits_after = guest.succeed(f"cat /run/user/{c_uid}/unrelated-wayland.log").splitlines()
        assert all(line.split()[2] == "socat" for line in shared_hits_after), f"browser or display connected to shared wayland-1: {shared_hits_after}"
  '';
}

{ inputs, pkgs }:
let
  inherit (pkgs) lib;

  syntheticDefinitions = [
    {
      id = "11111111-2222-4333-8444-555555555555";
      name = "google-calendar-alice";
      member = "alice";
    }
    {
      id = "22222222-3333-4444-8555-666666666666";
      name = "google-calendar-bob";
      member = "bob";
    }
  ];

  googleOrigin = "https://moot-broker.example.ts.net";
  googleSecretSentinel = "synthetic-google-client-secret-sentinel";
  discoveryTokenSentinel = "synthetic-discovery-token-sentinel";
  siblingSecretSentinel = "synthetic-sibling-secret-sentinel";
  authKeySentinel = "tskey-auth-synthetic-sentinel";

  fakeGoogleCerts =
    pkgs.runCommand "ts-broker-vm-fake-google-certs"
      {
        nativeBuildInputs = [
          pkgs.openssl
          pkgs.babashka
        ];
      }
      ''
        mkdir -p "$out"
        openssl req -x509 -newkey rsa:2048 -nodes \
          -keyout "$out/key.pem" -out "$out/cert.pem" -days 365 \
          -subj "/CN=oauth2.googleapis.com" \
          -addext "subjectAltName=DNS:oauth2.googleapis.com" 2>/dev/null
        bb -e '
          (import [java.io FileInputStream FileOutputStream]
                  [java.security KeyStore]
                  [java.security.cert CertificateFactory])
          (let [cf (CertificateFactory/getInstance "X.509")
                cert (with-open [in (FileInputStream. "'"$out/cert.pem"'")] (.generateCertificate cf in))
                ks (doto (KeyStore/getInstance "PKCS12") (.load nil nil))]
            (.setCertificateEntry ks "fake-google" cert)
            (with-open [out (FileOutputStream. "'"$out/trust.p12"'")]
              (.store ks out (.toCharArray "changeit"))))
        '
      '';

  tsBrokerWithTestCA = pkgs.runCommand "ts-broker-with-test-ca" { meta.mainProgram = "ts-broker"; } ''
    mkdir -p "$out/bin"
    cp ${pkgs.ts-broker}/bin/ts-broker "$out/bin/ts-broker"
    chmod +w "$out/bin/ts-broker"
    sed -i "s|--config|-Djavax.net.ssl.trustStore=${fakeGoogleCerts}/trust.p12 -Djavax.net.ssl.trustStoreType=PKCS12 -Djavax.net.ssl.trustStorePassword=changeit --config|" "$out/bin/ts-broker"
  '';

  fakeGoogleServer = pkgs.writers.writePython3 "fake-google-oauth" { flakeIgnore = [ "E501" ]; } ''
    import json
    import ssl
    import time
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
    from pathlib import Path
    from urllib.parse import parse_qs

    STATE_DIR = Path("/run/fake-google")
    STATE_DIR.mkdir(parents=True, exist_ok=True)


    class Handler(BaseHTTPRequestHandler):
        def log_message(self, fmt, *args):
            pass

        def do_POST(self):
            length = int(self.headers.get("Content-Length", "0"))
            raw = self.rfile.read(length).decode("utf-8")
            form = parse_qs(raw)
            if self.path != "/token" or form.get("grant_type") != ["refresh_token"]:
                self.send_response(400)
                self.end_headers()
                return
            (STATE_DIR / "entered").write_text(f"{time.monotonic():.3f}\n")
            deadline = time.monotonic() + 30.0
            while not (STATE_DIR / "release").exists() and time.monotonic() < deadline:
                time.sleep(0.05)
            body = json.dumps({
                "access_token": "synthetic-access-token-gen-2",
                "token_type": "Bearer",
                "expires_in": 3600,
                "refresh_token": "synthetic-refresh-token-gen-2",
            }).encode("utf-8")
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            try:
                self.wfile.write(body)
                self.wfile.flush()
                (STATE_DIR / "responded").write_text(f"{time.monotonic():.3f}\n")
            except OSError as exc:
                (STATE_DIR / "write-error").write_text(f"{type(exc).__name__}: {exc}\n")


    srv = ThreadingHTTPServer(("127.0.0.1", 443), Handler)
    ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    ctx.load_cert_chain("${fakeGoogleCerts}/cert.pem", "${fakeGoogleCerts}/key.pem")
    srv.socket = ctx.wrap_socket(srv.socket, server_side=True)
    (STATE_DIR / "ready").write_text("ready\n")
    srv.serve_forever()
  '';

  googleClientPayload = builtins.toJSON {
    web = {
      client_id = "synthetic-client-id.apps.googleusercontent.com";
      client_secret = googleSecretSentinel;
      redirect_uris = [ "${googleOrigin}/oauth/google/callback" ];
    };
  };

  unitProbeServer = pkgs.writeText "unit-probe-server.py" ''
    import json
    import os
    import socket
    import sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    port = int(sys.argv[1])

    class Handler(BaseHTTPRequestHandler):
        def log_message(self, format, *args):
            pass

        def _send_json(self, status, obj):
            body = json.dumps(obj).encode("utf-8")
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def do_GET(self):
            if self.path == "/ready":
                self.send_response(200)
                self.send_header("Content-Length", "0")
                self.end_headers()
                return
            if self.path == "/identity":
                self._send_json(200, {
                    "pid": os.getpid(),
                    "uid": os.getuid(),
                    "gid": os.getgid(),
                    "groups": sorted(os.getgroups()),
                })
                return
            self.send_response(404)
            self.end_headers()

        def do_POST(self):
            if self.path != "/probe":
                self.send_response(404)
                self.end_headers()
                return
            length = int(self.headers.get("Content-Length", "0"))
            req = json.loads(self.rfile.read(length).decode("utf-8"))
            sock_path = req["socket"]
            payload = req["payload"]
            s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            s.settimeout(5.0)
            try:
                s.connect(sock_path)
                s.sendall((payload + "\n").encode("utf-8"))
                data = b""
                while not data.endswith(b"\n"):
                    chunk = s.recv(4096)
                    if not chunk:
                        break
                    data += chunk
                self._send_json(200, {"ok": True, "raw": data.decode("utf-8")})
            except OSError as exc:
                self._send_json(200, {"ok": False, "errno": exc.errno, "error": type(exc).__name__})
            finally:
                s.close()

    ThreadingHTTPServer(("127.0.0.1", port), Handler).serve_forever()
  '';

  swampStub = pkgs.writeShellScriptBin "swamp" ''
    [ "$1" = serve ] || exit 64
    exec ${pkgs.python3.interpreter} ${unitProbeServer} 3414
  '';

  egressStub = pkgs.writeShellScriptBin "ts-egress" ''
    exec ${pkgs.python3.interpreter} ${unitProbeServer} 18081
  '';

  socketClient = pkgs.writers.writePython3 "unix-line-client" { } ''
    import socket
    import sys

    sock_path = sys.argv[1]
    payload = sys.argv[2]

    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    s.settimeout(5.0)
    try:
        s.connect(sock_path)
        s.sendall((payload + "\n").encode("utf-8"))
        data = b""
        while not data.endswith(b"\n"):
            chunk = s.recv(4096)
            if not chunk:
                break
            data += chunk
        sys.stdout.write(data.decode("utf-8"))
    finally:
        s.close()
  '';

  liveSocketListener = pkgs.writers.writePython3 "live-unix-listener" { } ''
    import os
    import signal
    import socket
    import sys

    sock_path = sys.argv[1]
    ready_path = sys.argv[2]

    if os.path.exists(sock_path):
        os.unlink(sock_path)

    srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    srv.bind(sock_path)
    os.chmod(sock_path, 0o660)
    srv.listen(8)

    with open(ready_path, "w") as fh:
        fh.write("ready\n")

    running = True


    def stop(_signum, _frame):
        global running
        running = False
        srv.close()


    signal.signal(signal.SIGTERM, stop)
    signal.signal(signal.SIGINT, stop)

    while running:
        try:
            conn, _ = srv.accept()
        except OSError:
            break
        try:
            conn.settimeout(2.0)
            if conn.recv(4096):
                conn.sendall(b'{"live":true}\n')
        finally:
            conn.close()
  '';
in
pkgs.testers.runNixOSTest {
  name = "ts-broker-connectors";

  nodes.ward = {
    imports = [
      ../modules/motd.nix
      ../modules/services/ts-broker.nix
      ../modules/services/ts-egress.nix
      ../modules/services/onepassword-systemd-credentials.nix
      ../modules/services/moot-lan-fronts.nix
      ../modules/services/household-swamp.nix
      {
        _module.args.inputs = lib.recursiveUpdate inputs {
          llm-agents.packages.${pkgs.stdenv.hostPlatform.system} = {
            swamp = swampStub;
          };
        };
      }
    ];

    options = {
      repo.secrets = lib.mkOption {
        type = lib.types.attrs;
        default = { };
      };
      site.net = lib.mkOption {
        type = lib.types.attrs;
        default = { };
      };
      modules.impermanence.enable = lib.mkEnableOption "";
      environment.persistence = lib.mkOption {
        type = lib.types.attrsOf (lib.types.attrsOf (lib.types.listOf lib.types.anything));
        default = { };
      };
    };

    config = {
      virtualisation = {
        cores = 2;
        memorySize = 1536;
      };
      networking.firewall.enable = false;
      networking.hosts."127.0.0.1" = [ "oauth2.googleapis.com" ];

      repo.secrets.global.domain = {
        home = "example.test";
        tailnet = "example.ts.net";
      };
      site.net.mgmt.hosts4.onepassword-connect = [ "127.0.0.1" ];

      environment.systemPackages = [
        pkgs.curl
        pkgs.jq
        pkgs.python3
        pkgs.sqlite
        pkgs.util-linux
      ];

      users.groups.wright-user = { };
      users.users.wright-user = {
        isSystemUser = true;
        group = "wright-user";
      };

      systemd.tmpfiles.rules = [
        "d /run/host-secrets 0700 root root -"
        "f+ /run/host-secrets/ts-broker-authkey 0400 root root - ${authKeySentinel}"
        "f+ /run/host-secrets/ts-authkey 0400 root root - ${authKeySentinel}"
        "f+ /run/host-secrets/ca-cert 0400 root root - synthetic-ca-cert"
        "f+ /run/host-secrets/ca-key 0400 root root - synthetic-ca-key"
        "f+ /run/host-secrets/op-connect-token 0400 root root - synthetic-connect-token"
        "d /run/swamp-host-secrets 0700 root root -"
        "f+ /run/swamp-host-secrets/household-swamp-swamp-api-key 0400 root root - synthetic-swamp-api-key"
        "f+ /run/swamp-host-secrets/household-swamp-op-connect-token 0400 root root - synthetic-swamp-connect-token"
        "d /var/lib/household-swamp-releases 0750 root household-swamp -"
        "d /var/lib/household-swamp-releases/test-release 0750 root household-swamp -"
        "d /var/lib/household-swamp-releases/test-release/household 0750 root household-swamp -"
        "d /var/lib/household-swamp-releases/test-release/household/.swamp 0750 root household-swamp -"
        "d /var/lib/household-swamp-releases/test-release/household/.swamp/pulled-extensions 0750 root household-swamp -"
        "d /var/lib/household-swamp-releases/test-release/pulled-extensions 0750 root household-swamp -"
        "f+ /var/lib/household-swamp-releases/test-release/revisions 0640 root household-swamp - test"
        "L+ /var/lib/household-swamp-releases/current - - - - test-release"
      ];

      modules.services.ts-broker = {
        enable = true;
        package = tsBrokerWithTestCA;
        hostname = "moot-broker";
        members = {
          "alice@example" = "alice";
          "bob@example" = "bob";
        };
        admins = [ "alice" ];
      };

      modules.services.ts-egress = {
        enable = true;
        package = egressStub;
        hostname = "ward";
        tag = "tag:moot-egress";
        dnsUpstream = "127.0.0.1:53";
        ca.enable = true;
        onepassword.url = "https://127.0.0.1:9443";
        broker.socket = "/run/ts-broker/decide.sock";
      };

      modules.services.household-swamp = {
        host = "ward";
        secretsDir = "/var/lib/household-swamp-secrets";
        hostSecrets = "/run/swamp-host-secrets";
      };

      systemd.services = {
        fake-google = {
          wantedBy = [ "multi-user.target" ];
          serviceConfig.ExecStart = fakeGoogleServer;
        };
        moot-lan-swamp.wantedBy = lib.mkForce [ ];
        moot-swamp-proxy.wantedBy = lib.mkForce [ ];
        household-swamp.serviceConfig.TimeoutStartSec = lib.mkForce "20s";
      };

      specialisation.connectors.configuration = {
        modules.services.ts-broker = {
          definitions = syntheticDefinitions;
          connectors = {
            enable = true;
            google.origin = googleOrigin;
            discovery.swampUrl = "http://127.0.0.1:3414";
          };
        };
        modules.services.ts-egress.connector.enable = true;
        modules.services.household-swamp.connectors.enable = true;
      };
    };
  };

  testScript = ''
    import json
    import shlex
    import time
    from datetime import timedelta

    DECIDE_SOCK = "/run/ts-broker/decide.sock"
    UI_SOCK = "/run/ts-broker/ui/ui.sock"
    CONN_SOCK = "/run/ts-broker-connector/connector.sock"
    SETUP_SOCK = "/run/ts-broker-connector/setup.sock"
    AUTH_SOCK = "/run/ts-broker-authorize/authorize.sock"
    GOOGLE_READER_SOCK = "/run/ts-broker-google-client.sock"
    DISCOVERY_READER_SOCK = "/run/ts-broker-discovery-token.sock"
    OPT_DIR = "/run/optional-host-secrets"
    GOOGLE_FILE = f"{OPT_DIR}/ts-broker-google-client"
    DISCOVERY_FILE = f"{OPT_DIR}/ts-broker-discovery-token"
    SIBLING_FILE = f"{OPT_DIR}/sibling-secret"

    SWAMP_PROBE_URL = "http://127.0.0.1:3414"
    EGRESS_PROBE_URL = "http://127.0.0.1:18081"

    ALICE_DEF = {
        "id": "11111111-2222-4333-8444-555555555555",
        "name": "google-calendar-alice",
    }

    DECIDE_REQ = json.dumps({
        "op": "decide",
        "identity": "tag:t3-alice",
        "node": "t3-alice",
        "groups": ["agents"],
        "modes": ["inject"],
        "credential": "BRK_UNKNOWN0",
        "host": "api.example.test",
        "header": "Authorization",
        "mode": "inject",
    })
    CONNECTOR_STATUS_REQ = json.dumps({
        "v": 1,
        "op": "status",
        "definition": ALICE_DEF,
        "member": "alice",
    })
    CONNECTOR_ACCOUNTS_REQ = json.dumps({
        "v": 1,
        "op": "accounts",
        "definition": ALICE_DEF,
        "member": "alice",
    })
    CONNECTOR_BAD_DEF_REQ = json.dumps({
        "v": 1,
        "op": "status",
        "definition": ALICE_DEF,
        "member": "bob",
    })
    SETUP_REPORT_REQ = json.dumps({
        "v": 1,
        "op": "report",
        "definition": ALICE_DEF,
        "member": "alice",
        "accountId": "acct_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "setup": "stp_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "complete": False,
        "failure": "provider",
    })
    AUTHORIZE_REQ = json.dumps({
        "op": "connector-authorize",
        "operation": "calendar.events.list",
        "access": "read",
        "definition": ALICE_DEF,
        "member": "alice",
        "accountId": "acct_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "calendarId": "cal_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "setup": None,
    })

    def probe_unit(base_url, sock, payload):
        body = json.dumps({"socket": sock, "payload": payload})
        raw = ward.succeed(
            f"curl -sf -X POST -H 'Content-Type: application/json' "
            f"-d {shlex.quote(body)} {base_url}/probe"
        )
        return json.loads(raw)

    def probe_unit_json(base_url, sock, payload):
        res = probe_unit(base_url, sock, payload)
        assert res["ok"], (base_url, sock, res)
        return json.loads(res["raw"])

    def unit_identity(base_url):
        return json.loads(ward.succeed(f"curl -sf {base_url}/identity"))

    def send_as(user, group, sock, payload, supp=None):
        props = [f"-p User={user}", f"-p Group={group}"]
        if supp:
            props.append(f"-p SupplementaryGroups={supp}")
        cmd = (
            f"systemd-run --wait --pipe --quiet {' '.join(props)} -- "
            f"{shlex.quote('${socketClient}')} {shlex.quote(sock)} {shlex.quote(payload)}"
        )
        return ward.execute(cmd)

    def send_json(user, group, sock, payload, supp=None):
        code, out = send_as(user, group, sock, payload, supp=supp)
        assert code == 0, (user, sock, supp, code, out)
        return json.loads(out)

    def ui_status(path, login):
        headers = f"-H {shlex.quote(f'Tailscale-User-Login: {login}')}" if login else ""
        return ward.succeed(
            f"runuser -u ts-broker -- curl -s --unix-socket {UI_SOCK} "
            f"-o /dev/null -w '%{{http_code}}' {headers} http://moot-broker.example.ts.net{path}"
        ).strip()

    def verify_ordinary_broker():
        assert probe_unit_json(EGRESS_PROBE_URL, DECIDE_SOCK, DECIDE_REQ) == {
            "decision": "deny",
            "reason": "unknown",
        }
        assert probe_unit_json(EGRESS_PROBE_URL, DECIDE_SOCK, AUTHORIZE_REQ) == {
            "decision": "deny",
            "reason": "malformed",
        }
        assert ui_status("/", "alice@example") == "200"
        assert ui_status("/admin", "alice@example") == "200"
        assert ui_status("/", "bob@example") == "200"
        assert ui_status("/accounts/google", "bob@example") == "200"
        assert ui_status("/admin", "bob@example") == "403"
        assert ui_status("/", "stranger@example") == "403"

    def write_optional_secrets(google=None, discovery=None):
        ward.succeed(f"install -d -m 0700 -o root -g root {OPT_DIR}")
        ward.succeed(f"printf %s {shlex.quote('${siblingSecretSentinel}')} > {SIBLING_FILE} && chmod 0400 {SIBLING_FILE}")
        if google is None:
            ward.succeed(f"rm -rf {GOOGLE_FILE}")
        else:
            ward.succeed(f"rm -rf {GOOGLE_FILE} && printf %s {shlex.quote(google)} > {GOOGLE_FILE} && chmod 0400 {GOOGLE_FILE}")
        if discovery is None:
            ward.succeed(f"rm -rf {DISCOVERY_FILE}")
        else:
            ward.succeed(f"rm -rf {DISCOVERY_FILE} && printf %s {shlex.quote(discovery)} > {DISCOVERY_FILE} && chmod 0400 {DISCOVERY_FILE}")

    def broker_journal_since(cursor):
        return ward.succeed(f"journalctl -u ts-broker.service --after-cursor={shlex.quote(cursor)} --no-pager -o cat")

    def current_cursor():
        return ward.succeed("journalctl -u ts-broker.service -n 1 --show-cursor --no-pager | sed -n 's/^-- cursor: //p'").strip()

    def wait_real_units():
        ward.wait_for_unit("ts-broker.service")
        ward.wait_for_unit("ts-egress.service")
        ward.wait_for_unit("household-swamp.service")
        ward.wait_until_succeeds(f"curl -sf {EGRESS_PROBE_URL}/ready", timeout=timedelta(seconds=30))
        ward.wait_until_succeeds(f"curl -sf {SWAMP_PROBE_URL}/ready", timeout=timedelta(seconds=30))

    start_all()
    ward.wait_for_unit("multi-user.target")
    wait_real_units()
    ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))

    baseline_gen = ward.succeed("readlink -f /run/current-system").strip()
    connectors_gen = f"{baseline_gen}/specialisation/connectors"

    with subtest("default baseline leaves connector sockets, groups, readers, and client unit memberships absent"):
        assert ward.succeed(f"stat -c '%U:%G %a' {DECIDE_SOCK}").strip() == "ts-broker:ts-broker-clients 660"
        assert ward.succeed("systemctl show -P KillMode ts-broker.service").strip() == "control-group"
        assert ward.succeed("systemctl show -P TimeoutStopUSec ts-broker.service").strip() == "1min 30s"
        ward.fail("test -e /run/ts-broker-connector")
        ward.fail("test -e /run/ts-broker-authorize")
        ward.fail("test -e /run/ts-egress-connector")
        ward.fail(f"test -e {GOOGLE_READER_SOCK}")
        ward.fail(f"test -e {DISCOVERY_READER_SOCK}")
        for grp in ["ts-broker-connector", "ts-broker-authorize", "ts-egress-connector"]:
            ward.fail(f"getent group {grp}")
        assert ward.succeed("systemctl show -P DynamicUser ts-egress.service").strip() == "yes"
        assert ward.succeed("systemctl show -P SupplementaryGroups ts-egress.service").strip() == "ts-broker-clients"
        assert ward.succeed("systemctl show -P SupplementaryGroups household-swamp.service").strip() == ""
        assert ward.succeed("systemctl show -P SupplementaryGroups household-swamp-sync.service").strip() == ""
        verify_ordinary_broker()

    with subtest("opt-in connectors start with minimal shell readers and real client unit SupplementaryGroups"):
        write_optional_secrets(google=${builtins.toJSON googleClientPayload}, discovery=${builtins.toJSON discoveryTokenSentinel})
        cursor = current_cursor()
        ward.succeed(f"{shlex.quote(connectors_gen)}/bin/switch-to-configuration switch", timeout=timedelta(seconds=180))
        wait_real_units()
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )

        exec_pre = ward.succeed("systemctl show -P ExecStartPre ts-broker.service").strip()
        assert "rm " not in exec_pre and "ts-broker-prepare" not in exec_pre, exec_pre
        assert ward.succeed("systemctl show -P KillMode ts-broker.service").strip() == "mixed"
        assert ward.succeed("systemctl show -P KillSignal ts-broker.service").strip() == "15"
        assert ward.succeed("systemctl show -P TimeoutStopUSec ts-broker.service").strip() == "2min"

        assert ward.succeed("stat -c '%U:%G %a' /run/ts-broker").strip() == "ts-broker:ts-broker-clients 750"
        assert ward.succeed(f"stat -c '%U:%G %a' {DECIDE_SOCK}").strip() == "ts-broker:ts-broker-clients 660"
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-broker-connector").strip() == "ts-broker:ts-broker-connector 2750"
        assert ward.succeed(f"stat -c '%U:%G %a' {CONN_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {SETUP_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-broker-authorize").strip() == "ts-broker:ts-broker-authorize 2750"
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {GOOGLE_READER_SOCK}").strip() == "root:root 600"
        assert ward.succeed(f"stat -c '%U:%G %a' {DISCOVERY_READER_SOCK}").strip() == "root:root 600"

        for grp in ["ts-broker-clients", "ts-broker-connector", "ts-broker-authorize", "ts-egress-connector"]:
            assert ward.succeed(f"getent group {grp} | cut -d: -f4").strip() == "", grp

        clients_gid = int(ward.succeed("getent group ts-broker-clients | cut -d: -f3").strip())
        conn_gid = int(ward.succeed("getent group ts-broker-connector | cut -d: -f3").strip())
        auth_gid = int(ward.succeed("getent group ts-broker-authorize | cut -d: -f3").strip())
        egress_conn_gid = int(ward.succeed("getent group ts-egress-connector | cut -d: -f3").strip())

        broker_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        broker_groups = [int(g) for g in ward.succeed(f"awk '/^Groups:/ {{$1=\"\"; print}}' /proc/{broker_pid}/status").split()]
        assert conn_gid not in broker_groups and auth_gid not in broker_groups, broker_groups

        assert ward.succeed("systemctl show -P DynamicUser ts-egress.service").strip() == "no"
        assert ward.succeed("systemctl show -P User ts-egress.service").strip() == "ts-egress"
        assert ward.succeed("systemctl show -P SupplementaryGroups ts-egress.service").strip() == "ts-broker-clients ts-broker-authorize"
        egress_id = unit_identity(EGRESS_PROBE_URL)
        assert egress_id["uid"] == int(ward.succeed("id -u ts-egress").strip()), egress_id
        assert clients_gid in egress_id["groups"] and auth_gid in egress_id["groups"], egress_id
        assert conn_gid not in egress_id["groups"] and egress_conn_gid not in egress_id["groups"], egress_id

        assert ward.succeed("systemctl show -P User household-swamp.service").strip() == "household-swamp"
        assert ward.succeed("systemctl show -P SupplementaryGroups household-swamp.service").strip() == "ts-broker-connector ts-egress-connector"
        swamp_id = unit_identity(SWAMP_PROBE_URL)
        assert swamp_id["uid"] == int(ward.succeed("id -u household-swamp").strip()), swamp_id
        assert conn_gid in swamp_id["groups"] and egress_conn_gid in swamp_id["groups"], swamp_id
        assert clients_gid not in swamp_id["groups"] and auth_gid not in swamp_id["groups"], swamp_id

        for unit in [
            "household-swamp-sync.service",
            "household-swamp-install.service",
            "moot-lan-swamp.service",
            "moot-swamp-proxy.service",
        ]:
            assert ward.succeed(f"systemctl show -P SupplementaryGroups {unit}").strip() == "", unit

        creds = sorted(ward.succeed("ls /run/credentials/ts-broker.service").split())
        assert creds == ["discovery-token", "google-client", "ts-authkey"], creds
        log = broker_journal_since(cursor)
        for token in ["google=running", "connector=running", "setup=running", "discovery=running", "authorize=running"]:
            assert token in log, (token, log)

    with subtest("real running client units reach only their authorized sockets; DAC and SO_PEERCRED isolate all other callers"):
        assert probe_unit_json(SWAMP_PROBE_URL, CONN_SOCK, CONNECTOR_STATUS_REQ) == {
            "v": 1,
            "ok": True,
            "configured": True,
            "accounts": {"connected": 0, "reconnect_required": 0, "disabled": 0},
        }
        assert probe_unit_json(SWAMP_PROBE_URL, CONN_SOCK, CONNECTOR_ACCOUNTS_REQ) == {
            "v": 1,
            "ok": True,
            "accounts": [],
        }
        assert probe_unit_json(SWAMP_PROBE_URL, CONN_SOCK, CONNECTOR_BAD_DEF_REQ) == {
            "v": 1,
            "ok": False,
            "error": "definition",
        }
        assert probe_unit_json(SWAMP_PROBE_URL, SETUP_SOCK, SETUP_REPORT_REQ) == {
            "v": 1,
            "ok": False,
            "error": "setup",
        }
        for sock, req in [(DECIDE_SOCK, DECIDE_REQ), (AUTH_SOCK, AUTHORIZE_REQ), (UI_SOCK, "")]:
            res = probe_unit(SWAMP_PROBE_URL, sock, req)
            assert not res["ok"], (sock, res)

        assert probe_unit_json(EGRESS_PROBE_URL, AUTH_SOCK, AUTHORIZE_REQ) == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()
        for sock, req in [(CONN_SOCK, CONNECTOR_STATUS_REQ), (SETUP_SOCK, SETUP_REPORT_REQ), (UI_SOCK, "")]:
            res = probe_unit(EGRESS_PROBE_URL, sock, req)
            assert not res["ok"], (sock, res)

        for user in ["household-swamp", "household-swamp-sync", "wright-user"]:
            for sock, req in [(CONN_SOCK, CONNECTOR_STATUS_REQ), (SETUP_SOCK, SETUP_REPORT_REQ), (AUTH_SOCK, AUTHORIZE_REQ), (DECIDE_SOCK, DECIDE_REQ)]:
                code, out = send_as(user, user, sock, req)
                assert code != 0, (user, sock, code, out)

        for user, supp in [
            ("household-swamp-sync", "ts-broker-connector"),
            ("ts-egress", "ts-broker-connector"),
            ("root", None),
        ]:
            assert send_json(user, user, CONN_SOCK, CONNECTOR_STATUS_REQ, supp=supp) == {
                "v": 1,
                "ok": False,
                "error": "peer",
            }
            assert send_json(user, user, SETUP_SOCK, SETUP_REPORT_REQ, supp=supp) == {
                "v": 1,
                "ok": False,
                "error": "peer",
            }

        for user, supp in [
            ("household-swamp", "ts-broker-authorize"),
            ("household-swamp-sync", "ts-broker-authorize"),
            ("root", None),
        ]:
            assert send_json(user, user, AUTH_SOCK, AUTHORIZE_REQ, supp=supp) == {
                "decision": "deny",
                "reason": "peer",
            }

        for user in ["household-swamp", "household-swamp-sync", "ts-egress", "wright-user"]:
            for sock in [GOOGLE_READER_SOCK, DISCOVERY_READER_SOCK]:
                code, _ = send_as(user, user, sock, "")
                assert code != 0, (user, sock)
        for cred_id, sock in [("google-client", GOOGLE_READER_SOCK), ("discovery-token", DISCOVERY_READER_SOCK)]:
            out = ward.succeed(
                f"systemd-run --wait --pipe --quiet -p LoadCredential={cred_id}:{sock} -- "
                f"${pkgs.bash}/bin/sh -c '${pkgs.coreutils}/bin/wc -c < \"$CREDENTIALS_DIRECTORY/{cred_id}\"'"
            ).strip()
            assert out == "0", f"unauthorized unit must receive 0 bytes from {sock}, got {out}"

    with subtest("restart and SIGKILL recovery retain modes, setgid groups, and real unit admission"):
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed(f"stat -c '%U:%G %a' {CONN_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {SETUP_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        assert probe_unit_json(SWAMP_PROBE_URL, CONN_SOCK, CONNECTOR_STATUS_REQ)["configured"] is True
        assert probe_unit_json(EGRESS_PROBE_URL, AUTH_SOCK, AUTHORIZE_REQ) == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()

        old_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        old_conn_ino = ward.succeed(f"stat -c %i {CONN_SOCK}").strip()
        old_auth_ino = ward.succeed(f"stat -c %i {AUTH_SOCK}").strip()
        ward.succeed("systemctl kill -s SIGKILL ts-broker.service")
        ward.wait_until_succeeds(
            f"test \"$(systemctl show -P MainPID ts-broker.service)\" != \"0\" "
            f"&& test \"$(systemctl show -P MainPID ts-broker.service)\" != \"{old_pid}\" "
            f"&& test -S {CONN_SOCK} && test \"$(stat -c %i {CONN_SOCK})\" != \"{old_conn_ino}\" "
            f"&& test -S {AUTH_SOCK} && test \"$(stat -c %i {AUTH_SOCK})\" != \"{old_auth_ino}\"",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed(f"stat -c '%U:%G %a' {CONN_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {SETUP_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        assert probe_unit_json(SWAMP_PROBE_URL, CONN_SOCK, CONNECTOR_STATUS_REQ)["configured"] is True
        assert probe_unit_json(EGRESS_PROBE_URL, AUTH_SOCK, AUTHORIZE_REQ) == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()

    with subtest("missing, malformed, oversized (broker and >1MiB systemd limits), and directory optional credentials keep ordinary broker running"):
        write_optional_secrets(google="not-json", discovery=None)
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK}",
            timeout=timedelta(seconds=60),
        )
        assert not probe_unit(EGRESS_PROBE_URL, AUTH_SOCK, AUTHORIZE_REQ)["ok"]
        log = broker_journal_since(cursor)
        assert "google=failed(invalid_json)" in log, log
        assert "discovery=failed(missing_token_file)" in log, log
        assert "authorize=failed(google_unconfigured)" in log, log
        assert probe_unit_json(SWAMP_PROBE_URL, CONN_SOCK, CONNECTOR_STATUS_REQ)["configured"] is False
        verify_ordinary_broker()

        ward.succeed(f"printf '\\xff\\xfe\\x00\\x01bad' > {GOOGLE_FILE} && chmod 0400 {GOOGLE_FILE}")
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK}", timeout=timedelta(seconds=60))
        log = broker_journal_since(cursor)
        assert "google=failed(invalid_utf8)" in log, log
        verify_ordinary_broker()

        ward.succeed(
            f"dd if=/dev/zero bs=1024 count=70 2>/dev/null | tr '\\0' 'a' > {GOOGLE_FILE} && chmod 0400 {GOOGLE_FILE}",
            f"dd if=/dev/zero bs=1024 count=10 2>/dev/null | tr '\\0' 'b' > {DISCOVERY_FILE} && chmod 0400 {DISCOVERY_FILE}",
        )
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK}", timeout=timedelta(seconds=60))
        log = broker_journal_since(cursor)
        assert "google=failed(too_large)" in log, log
        assert "discovery=failed(too_large)" in log, log
        verify_ordinary_broker()

        ward.succeed(f"dd if=/dev/zero bs=1024 count=2048 of={GOOGLE_FILE} 2>/dev/null && chmod 0400 {GOOGLE_FILE}")
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK}", timeout=timedelta(seconds=60))
        log = broker_journal_since(cursor)
        assert "google=failed(missing_file)" in log, log
        assert "authorize=failed(google_unconfigured)" in log, log
        verify_ordinary_broker()

        ward.succeed(
            f"rm -rf {GOOGLE_FILE} && install -d -m 0700 {GOOGLE_FILE}",
            f"printf %s {shlex.quote('${siblingSecretSentinel}')} > {GOOGLE_FILE}/sub && chmod 0400 {GOOGLE_FILE}/sub",
        )
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK}", timeout=timedelta(seconds=60))
        creds = sorted(ward.succeed("ls /run/credentials/ts-broker.service").split())
        assert creds == ["discovery-token", "google-client", "ts-authkey"], creds
        log = broker_journal_since(cursor)
        assert "google=failed(missing_file)" in log, log
        verify_ordinary_broker()

        write_optional_secrets(google=None, discovery=None)
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK}", timeout=timedelta(seconds=60))
        log = broker_journal_since(cursor)
        assert "google=failed(missing_file)" in log, log
        assert "discovery=failed(missing_token_file)" in log, log
        verify_ordinary_broker()

        write_optional_secrets(google=${builtins.toJSON googleClientPayload}, discovery=${builtins.toJSON discoveryTokenSentinel})
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        log = broker_journal_since(cursor)
        for token in ["google=running", "connector=running", "setup=running", "discovery=running", "authorize=running"]:
            assert token in log, (token, log)
        assert probe_unit_json(EGRESS_PROBE_URL, AUTH_SOCK, AUTHORIZE_REQ) == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()

    with subtest("no secret values leak to journals, database, or broker process metadata"):
        journal = ward.succeed("journalctl --no-pager -b")
        sentinels = [
            ${builtins.toJSON googleSecretSentinel},
            ${builtins.toJSON discoveryTokenSentinel},
            ${builtins.toJSON siblingSecretSentinel},
            ${builtins.toJSON authKeySentinel},
        ]
        for secret in sentinels:
            assert secret not in journal, f"secret leaked into journal: {secret}"
        for secret in [
            ${builtins.toJSON googleSecretSentinel},
            ${builtins.toJSON discoveryTokenSentinel},
            ${builtins.toJSON siblingSecretSentinel},
        ]:
            ward.fail(f"grep -rF {shlex.quote(secret)} /var/lib/ts-broker")
        cgroup = ward.succeed("systemctl show -P ControlGroup ts-broker.service").strip()
        pids = ward.succeed(f"cat /sys/fs/cgroup{cgroup}/cgroup.procs").split()
        assert len(pids) >= 2, pids
        for pid in pids:
            for secret in [
                ${builtins.toJSON googleSecretSentinel},
                ${builtins.toJSON discoveryTokenSentinel},
                ${builtins.toJSON siblingSecretSentinel},
            ]:
                ward.fail(f"grep -qaF {shlex.quote(secret)} /proc/{pid}/cmdline /proc/{pid}/environ")

    with subtest("runtime-owned guarded socket cleanup preserves regular files, directories, and live sockets, and cleans stale authorize.sock on missing Google"):
        guarded_failures = []

        ward.succeed("systemctl stop ts-broker.service")
        ward.succeed(
            f"rm -rf {CONN_SOCK} {AUTH_SOCK}",
            f"printf sentinel-conn > {CONN_SOCK} && chown ts-broker:ts-broker-connector {CONN_SOCK}",
            f"printf sentinel-auth > {AUTH_SOCK} && chown ts-broker:ts-broker-authorize {AUTH_SOCK}",
        )
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))
        verify_ordinary_broker()
        if ward.execute(f"test -f {CONN_SOCK} && test \"$(cat {CONN_SOCK})\" = sentinel-conn")[0] != 0:
            guarded_failures.append(f"regular_file_connector: expected regular file with sentinel-conn, got {ward.execute(f'stat -c %F {CONN_SOCK}')}")
        if ward.execute(f"test -f {AUTH_SOCK} && test \"$(cat {AUTH_SOCK})\" = sentinel-auth")[0] != 0:
            guarded_failures.append(f"regular_file_authorize: expected regular file with sentinel-auth, got {ward.execute(f'stat -c %F {AUTH_SOCK}')}")
        ward.succeed(f"systemctl stop ts-broker.service && rm -rf {CONN_SOCK} {AUTH_SOCK}")

        ward.succeed(
            f"install -d -m 0750 -o ts-broker -g ts-broker-connector {CONN_SOCK}",
            f"install -d -m 0750 -o ts-broker -g ts-broker-authorize {AUTH_SOCK}",
        )
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))
        verify_ordinary_broker()
        if ward.execute(f"test -d {CONN_SOCK}")[0] != 0:
            guarded_failures.append(f"empty_dir_connector: expected directory, got {ward.execute(f'stat -c %F {CONN_SOCK}')}")
        if ward.execute(f"test -d {AUTH_SOCK}")[0] != 0:
            guarded_failures.append(f"empty_dir_authorize: expected directory, got {ward.execute(f'stat -c %F {AUTH_SOCK}')}")
        ward.succeed(f"systemctl stop ts-broker.service && rm -rf {CONN_SOCK} {AUTH_SOCK}")

        ward.succeed(
            f"install -d -m 0750 -o ts-broker -g ts-broker-connector {CONN_SOCK} && printf keep > {CONN_SOCK}/keep",
            f"install -d -m 0750 -o ts-broker -g ts-broker-authorize {AUTH_SOCK} && printf keep > {AUTH_SOCK}/keep",
        )
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))
        verify_ordinary_broker()
        if ward.execute(f"test -d {CONN_SOCK} && test \"$(cat {CONN_SOCK}/keep)\" = keep")[0] != 0:
            guarded_failures.append("nonempty_dir_connector: did not survive")
        if ward.execute(f"test -d {AUTH_SOCK} && test \"$(cat {AUTH_SOCK}/keep)\" = keep")[0] != 0:
            guarded_failures.append("nonempty_dir_authorize: did not survive")
        ward.succeed(f"systemctl stop ts-broker.service && rm -rf {CONN_SOCK} {AUTH_SOCK}")

        ward.succeed("rm -f /run/ts-broker-connector/live-conn.ready /run/ts-broker-authorize/live-auth.ready")
        ward.succeed(
            f"systemd-run --unit=live-conn-holder -p User=ts-broker -p Group=ts-broker-connector -- "
            f"{shlex.quote('${liveSocketListener}')} {shlex.quote(CONN_SOCK)} /run/ts-broker-connector/live-conn.ready",
            f"systemd-run --unit=live-auth-holder -p User=ts-broker -p Group=ts-broker-authorize -- "
            f"{shlex.quote('${liveSocketListener}')} {shlex.quote(AUTH_SOCK)} /run/ts-broker-authorize/live-auth.ready",
        )
        ward.wait_for_file("/run/ts-broker-connector/live-conn.ready")
        ward.wait_for_file("/run/ts-broker-authorize/live-auth.ready")
        live_conn_ino = ward.succeed(f"stat -c %i {CONN_SOCK}").strip()
        live_auth_ino = ward.succeed(f"stat -c %i {AUTH_SOCK}").strip()
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))
        verify_ordinary_broker()
        after_conn_ino = ward.succeed(f"stat -c %i {CONN_SOCK}").strip()
        after_auth_ino = ward.succeed(f"stat -c %i {AUTH_SOCK}").strip()
        conn_reply = probe_unit(SWAMP_PROBE_URL, CONN_SOCK, "{}")
        auth_reply = probe_unit(EGRESS_PROBE_URL, AUTH_SOCK, "{}")
        if after_conn_ino != live_conn_ino or not conn_reply["ok"] or json.loads(conn_reply["raw"]) != {"live": True}:
            guarded_failures.append(f"live_socket_connector: inode {live_conn_ino}->{after_conn_ino}, reply={conn_reply}")
        if after_auth_ino != live_auth_ino or not auth_reply["ok"] or json.loads(auth_reply["raw"]) != {"live": True}:
            guarded_failures.append(f"live_socket_authorize: inode {live_auth_ino}->{after_auth_ino}, reply={auth_reply}")
        ward.succeed("systemctl stop live-conn-holder live-auth-holder ts-broker.service")
        ward.succeed(f"rm -rf {CONN_SOCK} {AUTH_SOCK} /run/ts-broker-connector/live-conn.ready /run/ts-broker-authorize/live-auth.ready")

        write_optional_secrets(google=${builtins.toJSON googleClientPayload}, discovery=${builtins.toJSON discoveryTokenSentinel})
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )
        write_optional_secrets(google=None, discovery=${builtins.toJSON discoveryTokenSentinel})
        old_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        cursor = current_cursor()
        ward.succeed("systemctl kill -s SIGKILL ts-broker.service")
        ward.wait_until_succeeds(
            f"test \"$(systemctl show -P MainPID ts-broker.service)\" != \"0\" "
            f"&& test \"$(systemctl show -P MainPID ts-broker.service)\" != \"{old_pid}\" "
            f"&& test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK}",
            timeout=timedelta(seconds=60),
        )
        log = broker_journal_since(cursor)
        assert "google=failed(missing_file)" in log, log
        assert "authorize=failed(google_unconfigured)" in log, log
        verify_ordinary_broker()
        if ward.execute(f"test -e {AUTH_SOCK}")[0] == 0:
            guarded_failures.append("stale_authorize_after_sigkill_missing_google: authorize.sock lingered (runtime must remove stale authorize socket when Google is unconfigured)")

        ward.succeed("systemctl stop ts-broker.service")
        ward.succeed(f"rm -rf {AUTH_SOCK} && printf sentinel-auth-missing-google > {AUTH_SOCK} && chown ts-broker:ts-broker-authorize {AUTH_SOCK}")
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK}", timeout=timedelta(seconds=60))
        verify_ordinary_broker()
        if ward.execute(f"test -f {AUTH_SOCK} && test \"$(cat {AUTH_SOCK})\" = sentinel-auth-missing-google")[0] != 0:
            guarded_failures.append("regular_file_authorize_missing_google: did not survive")

        assert guarded_failures == [], "runtime-owned guarded socket cleanup failures:\n" + "\n".join(guarded_failures)

    with subtest("systemd stop drains delayed synthetic Google rotation through ts-plug and persists generation across restart"):
        DB = "/var/lib/ts-broker/broker.db"
        ward.wait_for_file("/run/fake-google/ready")
        write_optional_secrets(google=${builtins.toJSON googleClientPayload}, discovery=${builtins.toJSON discoveryTokenSentinel})
        ward.succeed("systemctl stop ts-broker.service")
        ward.succeed(f"rm -rf {AUTH_SOCK} /run/fake-google/entered /run/fake-google/release /run/fake-google/responded /run/fake-google/write-error")
        seed_sql = """
        DELETE FROM google_selection;
        DELETE FROM google_calendar;
        DELETE FROM google_link;
        DELETE FROM google_connection;
        INSERT INTO google_connection (id, issuer, client_id, subject, refresh_token, scopes, working, generation, created, updated)
        VALUES (1, 'https://accounts.google.com', 'synthetic-client-id.apps.googleusercontent.com', '100000000000000000001',
                'synthetic-refresh-token-gen-1',
                '["openid","email","https://www.googleapis.com/auth/calendar.calendarlist.readonly","https://www.googleapis.com/auth/calendar.events"]',
                1, 1, '2026-12-22T00:00:00Z', '2026-12-22T00:00:00Z');
        INSERT INTO google_link (account_id, member, connection, label, ceiling, state, revision, created, updated)
        VALUES ('acct_aaaaaaaaaaaaaaaaaaaaaaaaaa', 'alice', 1, 'Personal', 'edit', 'ok', 'rev-1', '2026-12-22T00:00:00Z', '2026-12-22T00:00:00Z');
        INSERT INTO google_calendar (calendar_id, account_id, google_id)
        VALUES ('cal_aaaaaaaaaaaaaaaaaaaaaaaaaa', 'acct_aaaaaaaaaaaaaaaaaaaaaaaaaa', 'family@group.calendar.example.test');
        INSERT INTO google_selection (calendar_id, name, access_role, access)
        VALUES ('cal_aaaaaaaaaaaaaaaaaaaaaaaaaa', 'Family', 'writer', 'read');
        """
        ward.succeed(f"sqlite3 {DB} {shlex.quote(seed_sql)}")
        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )

        wrapper_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        assert wrapper_pid.isdigit() and int(wrapper_pid) > 1, wrapper_pid
        cgroup = ward.succeed("systemctl show -P ControlGroup ts-broker.service").strip()
        cgroup_pids = ward.succeed(f"cat /sys/fs/cgroup{cgroup}/cgroup.procs").split()
        child_pids = [p for p in cgroup_pids if p != wrapper_pid]
        assert len(child_pids) == 1, f"expected one broker child alongside wrapper {wrapper_pid}, got {cgroup_pids}"
        child_pid = child_pids[0]

        probe_body = json.dumps({"socket": AUTH_SOCK, "payload": AUTHORIZE_REQ})
        ward.succeed(
            "systemd-run --unit=drain-auth-probe --no-block -- "
            f"${pkgs.curl}/bin/curl -sf -X POST -H 'Content-Type: application/json' "
            f"-d {shlex.quote(probe_body)} {EGRESS_PROBE_URL}/probe"
        )
        ward.wait_for_file("/run/fake-google/entered")

        cursor = current_cursor()
        t0 = time.monotonic()
        ward.succeed("systemctl stop --no-block ts-broker.service")
        ward.wait_until_succeeds(
            "test \"$(systemctl show -P SubState ts-broker.service)\" = stop-sigterm",
            timeout=timedelta(seconds=15),
        )
        deadline = time.monotonic() + 15.0
        while "stopping command gracefully" not in broker_journal_since(cursor):
            assert time.monotonic() < deadline, broker_journal_since(cursor)
            time.sleep(0.1)

        assert ward.succeed("systemctl show -P MainPID ts-broker.service").strip() == wrapper_pid
        ward.succeed(f"kill -0 {wrapper_pid} && kill -0 {child_pid}")

        ward.succeed("systemctl kill -s SIGTERM --kill-who=main ts-broker.service")
        deadline = time.monotonic() + 15.0
        while "ignoring repeated signal" not in broker_journal_since(cursor):
            assert time.monotonic() < deadline, broker_journal_since(cursor)
            time.sleep(0.1)

        time.sleep(1.5)
        assert ward.succeed("systemctl show -P MainPID ts-broker.service").strip() == wrapper_pid
        assert ward.succeed("systemctl show -P SubState ts-broker.service").strip() == "stop-sigterm"
        ward.succeed(f"kill -0 {wrapper_pid} && kill -0 {child_pid}")
        ward.fail("test -e /run/fake-google/responded")

        ward.succeed("touch /run/fake-google/release")
        ward.wait_until_succeeds(
            "test \"$(systemctl show -P ActiveState ts-broker.service)\" = inactive",
            timeout=timedelta(seconds=30),
        )
        elapsed = time.monotonic() - t0
        assert elapsed >= 1.5, f"systemctl stop returned too quickly ({elapsed:.2f}s); child did not drain"
        assert ward.succeed("systemctl show -P Result ts-broker.service").strip() == "success"
        assert ward.succeed("systemctl show -P ExecMainStatus ts-broker.service").strip() == "0"
        ward.fail(f"kill -0 {wrapper_pid}")
        ward.fail(f"kill -0 {child_pid}")
        ward.succeed("test -e /run/fake-google/release")
        ward.succeed("test -e /run/fake-google/responded")
        ward.fail("test -e /run/fake-google/write-error")
        for sock in [CONN_SOCK, SETUP_SOCK, AUTH_SOCK]:
            ward.fail(f"test -e {sock}")

        log = broker_journal_since(cursor)
        assert "stopping command gracefully" in log, log
        assert "ignoring repeated signal" in log, log
        assert "command exited cleanly" in log, log
        assert "shutdown incomplete" not in log, log
        assert "sending SIGKILL" not in log, log
        assert "ts-broker.service: Deactivated successfully." in log, log

        ward.succeed("systemctl start ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )
        persisted = ward.succeed(
            f"sqlite3 {DB} 'select generation, refresh_token from google_connection where id = 1;'"
        ).strip()
        assert persisted == "2|synthetic-refresh-token-gen-2", persisted

    with subtest("unexpected child SIGKILL during systemd stop propagates failure to systemd"):
        ward.succeed("rm -f /run/fake-google/entered /run/fake-google/release /run/fake-google/responded /run/fake-google/write-error")
        wrapper_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        assert wrapper_pid.isdigit() and int(wrapper_pid) > 1, wrapper_pid
        cgroup = ward.succeed("systemctl show -P ControlGroup ts-broker.service").strip()
        cgroup_pids = ward.succeed(f"cat /sys/fs/cgroup{cgroup}/cgroup.procs").split()
        child_pids = [p for p in cgroup_pids if p != wrapper_pid]
        assert len(child_pids) == 1, f"expected one broker child alongside wrapper {wrapper_pid}, got {cgroup_pids}"
        child_pid = child_pids[0]

        probe_body = json.dumps({"socket": AUTH_SOCK, "payload": AUTHORIZE_REQ})
        ward.succeed(
            "systemd-run --unit=sigkill-auth-probe --no-block -- "
            f"${pkgs.curl}/bin/curl -sf -X POST -H 'Content-Type: application/json' "
            f"-d {shlex.quote(probe_body)} {EGRESS_PROBE_URL}/probe"
        )
        ward.wait_for_file("/run/fake-google/entered")

        cursor = current_cursor()
        ward.succeed("systemctl stop --no-block ts-broker.service")
        ward.wait_until_succeeds(
            "test \"$(systemctl show -P SubState ts-broker.service)\" = stop-sigterm",
            timeout=timedelta(seconds=15),
        )
        deadline = time.monotonic() + 15.0
        while "stopping command gracefully" not in broker_journal_since(cursor):
            assert time.monotonic() < deadline, broker_journal_since(cursor)
            time.sleep(0.1)

        ward.succeed(f"kill -KILL {child_pid}")
        ward.wait_until_succeeds(
            "test \"$(systemctl show -P ActiveState ts-broker.service)\" = failed",
            timeout=timedelta(seconds=15),
        )
        assert ward.succeed("systemctl show -P Result ts-broker.service").strip() == "exit-code"
        assert ward.succeed("systemctl show -P ExecMainStatus ts-broker.service").strip() == "1"
        log = broker_journal_since(cursor)
        assert "command exited unexpectedly during shutdown" in log, log
        assert "command exited cleanly" not in log, log
        assert "Deactivated successfully." not in log, log

        ward.succeed("touch /run/fake-google/release")
        ward.succeed("systemctl reset-failed ts-broker.service")

    with subtest("rollback to baseline restores default wrapper shutdown and keeps ordinary broker running"):
        ward.succeed(f"{shlex.quote(baseline_gen)}/bin/switch-to-configuration test", timeout=timedelta(seconds=180))
        wait_real_units()
        ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))
        assert ward.succeed("systemctl show -P KillMode ts-broker.service").strip() == "control-group"
        assert ward.succeed("systemctl show -P TimeoutStopUSec ts-broker.service").strip() == "1min 30s"
        verify_ordinary_broker()
  '';
}

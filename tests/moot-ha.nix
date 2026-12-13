{ pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  secrets = "/run/moot-ha-test";
  homeAssistant = pkgs.writeText "home-assistant.py" ''
    import json, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Recorder(BaseHTTPRequestHandler):
        def reply(self):
            length = int(self.headers.get("content-length", 0))
            body = self.rfile.read(length).decode() if length else ""
            with open(sys.argv[1], "a") as log:
                log.write(json.dumps({"method": self.command, "path": self.path, "body": body,
                                      "headers": {k.lower(): v for k, v in self.headers.items()}}) + "\n")
            self.send_response(200)
            self.send_header("set-cookie", "session=minted")
            self.send_header("content-type", "application/json")
            self.send_header("content-length", "11")
            self.end_headers()
            self.wfile.write(b'{"ok":true}')
        do_GET = do_POST = do_DELETE = reply

    ThreadingHTTPServer(("10.9.4.25", 8123), Recorder).serve_forever()
  '';
in
pkgs.testers.runNixOSTest {
  name = "moot-ha";
  nodes.debord =
    { config, ... }:
    {
      imports = [
        ../modules/motd.nix
        ../modules/site/gatus.nix
        ../modules/services/caddy.nix
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/moot-lan-fronts.nix
        ../modules/services/ingress-home-assistant.nix
        ../hosts/debord/moot-ha.nix
      ];
      options = {
        repo.secrets = stub;
        site.net = stub;
        environment.persistence = stub;
      };
      config = {
        environment.systemPackages = [
          pkgs.curl
          pkgs.jq
          pkgs.python3
        ];
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        repo.secrets.home-ops.homeDomain = "example.test";
        modules.services.ingress-home-assistant.enable = true;
        modules.services.caddy.edge = {
          certificateHosts = [ "home.example.test" ];
          acmeEmail = "admin@example.test";
        };
        systemd.services = {
          caddy-env-setup = {
            serviceConfig = {
              LoadCredential = lib.mkForce [ ];
              ExecStartPre = lib.mkForce [ ];
            };
            script = lib.mkForce "echo DESEC_API_TOKEN=test > /run/caddy-env/caddy.env";
          };
          caddy.wantedBy = lib.mkForce [ ];
          moot-ha-proxy = {
            wantedBy = lib.mkForce [ ];
            serviceConfig.LoadCredential = lib.mkForce [
              "token:${secrets}/token"
              "webhook-id:${secrets}/webhook-id"
            ];
          };
          moot-lan-ha.wantedBy = lib.mkForce [ ];
        };
        assertions = [
          {
            assertion =
              config.modules.services.onepassword-systemd-credentials.consumers.moot-lan-ha == {
                ts-authkey = "op://home-ops-prod/moot-ha/auth-key";
              };
            message = "moot-ha logs in with its own auth key";
          }
          {
            assertion = !(config.modules.services.onepassword-systemd-credentials.consumers ? caddy);
            message = "debord's Caddy holds no 1Password credentials for moot-ha";
          }
        ];
      };
    };

  testScript = ''
    import json

    token = "test-ha-token-0f3c9a"
    webhook = "mcp_real_7b1e2d"
    requests = "/tmp/home-assistant.jsonl"
    sock = "/run/moot-ha-proxy/http.sock"
    front = "http://moot-ha.example.ts.net"
    as_front = "runuser -u moot-lan --"
    responses = []

    def call(want, args):
        out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/body --unix-socket {sock} -w '\\n%{{http_code}}' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {args}")
        headers, code = out.rsplit("\n", 1)
        body = debord.succeed("cat /tmp/body")
        responses.append(headers + body)
        assert code == str(want), f"{args}: {code}, want {want}: {body}"
        assert "set-cookie" not in headers.lower(), headers
        return body

    def recorded():
        return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

    def last():
        return recorded()[-1]

    debord.wait_for_unit("multi-user.target")
    debord.succeed("ip addr add 10.9.4.25/32 dev lo")
    debord.succeed(f"touch {requests}")
    debord.succeed(f"python3 ${homeAssistant} {requests} >/dev/null 2>&1 &")
    debord.wait_for_open_port(8123, "10.9.4.25")

    with subtest("the proxy reads the token and webhook id from its own credentials"):
        debord.succeed("install -d -m 0700 ${secrets}")
        debord.succeed(f"printf %s {token} > ${secrets}/token")
        debord.succeed(f"printf %s {webhook} > ${secrets}/webhook-id")
        debord.succeed("systemctl start caddy moot-ha-proxy")
        debord.wait_for_unit("caddy.service")
        debord.wait_for_unit("moot-ha-proxy.service")
        debord.wait_for_file(sock)

    with subtest("the MCP webhook arrives on the real id, without the caller's credentials"):
        call(200, f"-X POST -H 'Content-Type: application/json' -d '{{\"jsonrpc\":\"2.0\"}}' '{front}/api/webhook/mcp_homestead?x=1'")
        got = last()
        assert got["method"] == "POST" and got["path"] == f"/api/webhook/{webhook}?x=1", got
        assert got["body"] == '{"jsonrpc":"2.0"}', got
        assert "authorization" not in got["headers"] and "cookie" not in got["headers"], got
        assert not any(h.startswith("x-forwarded-") for h in got["headers"]), got
        call(200, f"-X POST '{front}/api/webhook/mcp_dummy/catalog/search'")
        assert last()["path"] == f"/api/webhook/{webhook}/catalog/search", last()
        call(200, f"'{front}/api/webhook/mcp_dummy'")
        assert last()["method"] == "GET" and last()["path"] == f"/api/webhook/{webhook}", last()

    with subtest("REST calls carry the homestead token in place of the caller's"):
        call(200, f"'{front}/api/states'")
        got = last()
        assert got["path"] == "/api/states", got
        assert got["headers"]["authorization"] == f"Bearer {token}", got
        assert "cookie" not in got["headers"], got
        assert not any(h.startswith("x-forwarded-") for h in got["headers"]), got
        call(200, f"-X POST -d '{{}}' '{front}/api/services/light/turn_on'")
        assert last()["headers"]["authorization"] == f"Bearer {token}", last()
        call(200, f"'{front}/api/webhook/other'")
        assert last()["path"] == "/api/webhook/other" and last()["headers"]["authorization"] == f"Bearer {token}", last()

    with subtest("everything outside /api/ is refused before it reaches Home Assistant"):
        before = len(recorded())
        for args in [
            f"'{front}/'",
            f"'{front}/api'",
            f"-X POST '{front}/auth/token'",
            f"'{front}/auth/authorize'",
            f"'{front}/local/x.js'",
            f"'{front}/manifest.json'",
            f"--path-as-is '{front}/api/../auth/token'",
            f"--path-as-is '{front}/api/%2e%2e/auth/token'",
            f"--path-as-is '{front}/api/webhook/mcp_x/..%2f..%2fauth/token'",
            f"'{front}/api/webhook/mcp_x%2fother'",
        ]:
            call(403, args)
        assert len(recorded()) == before, recorded()[before:]

    with subtest("the secrets appear in no response or store path, and the proxy has no admin API"):
        for r in responses:
            assert token not in r and webhook not in r, r
        pid = debord.succeed("systemctl show -P MainPID moot-ha-proxy").strip()
        listening = debord.succeed(f"ss -Hltnp | awk '/pid={pid},/ {{print $4}}'").split()
        assert listening == [], listening
        for user in ["nobody", "caddy"]:
            debord.fail(f"runuser -u {user} -- curl -s --unix-socket {sock} {front}/api/states")
        debord.fail("curl -s --unix-socket /run/caddy/admin.sock http://localhost/config/")
        admin = debord.succeed("curl -s http://127.0.0.1:2019/config/")
        assert "moot-ha" not in admin, admin
        leaked = debord.succeed(f"nix-store -qR /run/current-system | xargs grep -rlFs -e {token} -e {webhook} || true")
        assert leaked == "", leaked

    with subtest("an upstream failure logs no secret"):
        debord.succeed("pkill -f home-assistant.py")
        call(502, f"-X POST '{front}/api/webhook/mcp_homestead'")
        call(502, f"'{front}/api/states'")
        journal = debord.succeed("journalctl -u moot-ha-proxy --no-pager -o cat")
        assert token not in journal and webhook not in journal, journal

    with subtest("debord's Caddy neither holds moot-ha's credentials nor depends on the proxy"):
        caddy = debord.succeed("systemctl show -P LoadCredential -P Requires -P Wants -P BindsTo -P PartOf caddy")
        assert "moot-ha" not in caddy, caddy
        debord.succeed("systemctl stop moot-ha-proxy")
        debord.succeed("systemctl is-active caddy")
        debord.succeed("rm ${secrets}/token")
        debord.fail("systemctl start moot-ha-proxy")
        debord.succeed("systemctl is-active caddy")

    with subtest("the front is the moot-ha node, and pipes SSH from homestead to Home Assistant"):
        start = debord.succeed("systemctl show -P ExecStart moot-lan-ha").split("path=")[1].split(" ")[0]
        script = debord.succeed(f"cat {start}")
        for want in [
            "-hostname moot-ha ",
            "-advertise-tags tag:moot-ha ",
            f"-https-port 443:unix:{sock} ",
            "-ssh-stdio 10.9.4.25:22 -ssh-allow-tags tag:moot-homestead\n",
        ]:
            assert want in script, script
  '';
}

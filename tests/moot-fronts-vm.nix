{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  hindsightApiKey = "/run/hindsight-test/api-key";
  householdSocket = "/run/household-hindsight/http.sock";
  haSecrets = "/run/moot-ha-test";
  swampSecrets = "/run/moot-swamp-test";
  ciAuthKey = "/run/moot-ci-test/ts-authkey";
  ciSecrets = "/run/moot-ci-proxy-test";
  nixbotPort = 13500;

  hindsightServer = pkgs.writeText "hindsight-api.py" ''
    import json, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Recorder(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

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

        do_GET = do_POST = do_PATCH = do_PUT = do_DELETE = reply

    ThreadingHTTPServer(("127.0.0.1", 8888), Recorder).serve_forever()
  '';

  householdClient = pkgs.writeText "household-hindsight.mjs" ''
    import { request } from "node:http";
    import assert from "node:assert/strict";

    const [socketPath, calls] = Deno.args;
    for (const [path, body] of JSON.parse(calls)) {
      const response = await new Promise((resolve, reject) => {
        const req = request({
          socketPath, path, method: "POST", agent: false,
          headers: { Host: "localhost", "Content-Type": "application/json" },
        }, resolve);
        req.on("error", reject);
        req.end(JSON.stringify(body));
      });
      assert.equal(response.statusCode, 200, path);
      assert.equal(response.headers["set-cookie"], undefined);
      let result = "";
      for await (const chunk of response) result += chunk;
      assert.deepEqual(JSON.parse(result), { ok: true });
    }
  '';

  homeAssistantServer = pkgs.writeText "home-assistant.py" ''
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

  nixbotServer = pkgs.writeText "nixbot.py" ''
    import json, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Recorder(BaseHTTPRequestHandler):
        def reply(self):
            with open(sys.argv[1], "a") as log:
                log.write(json.dumps({"method": self.command, "path": self.path,
                                      "headers": {k.lower(): v for k, v in self.headers.items()}}) + "\n")
            self.send_response(200)
            self.send_header("set-cookie", "session=minted")
            self.send_header("content-type", "application/json")
            self.send_header("content-length", "11")
            self.end_headers()
            if self.command != "HEAD":
                self.wfile.write(b'{"ok":true}')
        do_GET = do_HEAD = do_POST = do_PUT = do_DELETE = reply

    ThreadingHTTPServer(("127.0.0.1", ${toString nixbotPort}), Recorder).serve_forever()
  '';

  swampServer = pkgs.writeText "swamp-serve.py" ''
    import base64, hashlib, json, os, subprocess, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Recorder(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def record(self, body):
            with open(sys.argv[1], "a") as log:
                log.write(json.dumps({"method": self.command, "path": self.path, "body": body,
                                      "headers": {k.lower(): v for k, v in self.headers.items()}}) + "\n")

        def echo_frames(self):
            accept = base64.b64encode(hashlib.sha1((self.headers["sec-websocket-key"] +
                "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode()).digest()).decode()
            self.send_response(101)
            self.send_header("upgrade", "websocket")
            self.send_header("connection", "Upgrade")
            self.send_header("sec-websocket-accept", accept)
            self.end_headers()
            head = self.rfile.read(2)
            length = head[1] & 0x7F
            if length == 126:
                length = int.from_bytes(self.rfile.read(2), "big")
            mask = self.rfile.read(4)
            data = bytes(b ^ mask[i % 4] for i, b in enumerate(self.rfile.read(length)))
            reply = b"echo:" + data
            self.wfile.write(bytes([0x81, len(reply)]) + reply)
            self.wfile.flush()

        def reply(self):
            length = int(self.headers.get("content-length", 0))
            body = self.rfile.read(length).decode() if length else ""
            self.record(body)
            if len(sys.argv) > 2 and self.path == "/test-hindsight":
                assert not os.access("${hindsightApiKey}", os.R_OK)
                assert not os.access("/run/credentials/household-hindsight.service/api-key", os.R_OK)
                subprocess.run([
                    "deno", "run", "-A", "--no-config", "--cached-only",
                    "${householdClient}", "${householdSocket}", body,
                ], env=dict(os.environ, NO_PROXY="localhost", DENO_DIR="/tmp/deno-household"), check=True)
            if self.headers.get("upgrade", "").lower() == "websocket":
                return self.echo_frames()
            self.send_response(200)
            self.send_header("set-cookie", "session=minted")
            self.send_header("content-type", "application/json")
            self.send_header("content-length", "11")
            self.end_headers()
            self.wfile.write(b'{"ok":true}')

        def do_GET(self):
            if len(sys.argv) > 2 and self.path == "/ready":
                with open(sys.argv[2] + "/README.md") as readme:
                    ready = "never ready" not in readme.read()
                self.send_response(200 if ready else 503)
                self.send_header("content-length", "0")
                self.end_headers()
                return
            self.reply()

        do_POST = reply

    ThreadingHTTPServer(("127.0.0.1", 3414), Recorder).serve_forever()
  '';

  swamp = pkgs.writeShellScriptBin "swamp" ''
    [ "$1" = serve ] || exit 64
    exec ${pkgs.python3.interpreter} ${swampServer} /var/lib/household-swamp/requests.jsonl "''${*: -1}"
  '';

  probe = pkgs.writeShellScript "household-swamp-probe" ''
    set -eu
    repo=$(readlink -f /var/lib/household-swamp-releases/current)/household
    touch "$repo/.swamp/probe"
    if touch "$repo/README.md" 2>/dev/null; then exit 1; fi
    test -f "$repo/../swamp-extensions/README.md"
    test "$(cat "$repo/.swamp/pulled-extensions/@swamp/1password/manifest.yaml")" = pinned
    if touch "$repo/.swamp/pulled-extensions/x" 2>/dev/null; then exit 1; fi
    "$(which deno)" --version > /dev/null
    echo "$repo" > /var/lib/household-swamp/probe-repo
  '';

  install = pkgs.writeShellScript "household-swamp-install-stub" ''
    set -eu
    cd /var/lib/household-swamp-install
    rm -rf repo
    mkdir -p repo/.swamp/pulled-extensions/@swamp/1password
    test "$(cat /run/household-swamp-install-input/upstream_extensions.json)" = '{"@swamp/1password":{}}'
    test -f /run/household-swamp-install-input/.swamp.yaml
    echo pinned > repo/.swamp/pulled-extensions/@swamp/1password/manifest.yaml
    echo "$SWAMP_API_KEY_FILE" > repo/api-key-file
  '';
in
pkgs.testers.runNixOSTest {
  name = "moot-fronts";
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
        ../hosts/debord/moot-hindsight.nix
        ../hosts/debord/moot-ha.nix
        ../hosts/debord/household-swamp.nix
        ../hosts/debord/mycroft-calendar.nix
        ../hosts/mootforge/moot-ci.nix
        {
          _module.args.inputs = lib.recursiveUpdate inputs {
            llm-agents.packages.${pkgs.stdenv.hostPlatform.system} = { inherit swamp; };
          };
        }
      ];
      options = {
        modules.services.hindsight = stub;
        sops = stub;
        repo.secrets = stub;
        site.net = stub;
        environment.persistence = lib.mkOption {
          type = lib.types.attrsOf (lib.types.attrsOf (lib.types.listOf lib.types.anything));
          default = { };
        };
        services.nixbot = stub;
      };
      config = {
        virtualisation.cores = 4;
        virtualisation.memorySize = 2048;
        environment.systemPackages = [
          pkgs.curl
          pkgs.git
          pkgs.jq
          pkgs.python3
          pkgs.websocat
        ];
        programs.git = {
          enable = true;
          config.url."file:///srv/git/".insteadOf = "https://git.example.test/sc/";
        };
        modules.services.hindsight.ports.api = 8888;
        sops.secrets."hindsight/api-key".path = hindsightApiKey;
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        repo.secrets = {
          global.domain = {
            home = "example.test";
            tailnet = "example.ts.net";
          };
          home-ops.homeDomain = "example.test";
        };
        site.net.mgmt.hosts4.onepassword-connect = [ "127.0.0.1" ];
        services.nixbot = {
          domain = "ci.example.test";
          port = nixbotPort;
        };
        modules.services.ingress-home-assistant.enable = true;
        modules.services.caddy.edge = {
          certificateHosts = [ "home.example.test" ];
          acmeEmail = "admin@example.test";
        };
        users.users.other-front = {
          isSystemUser = true;
          group = "other-front";
        };
        users.groups.other-front = { };
        systemd.services = {
          caddy-env-setup = {
            serviceConfig = {
              LoadCredential = lib.mkForce [ ];
              ExecStartPre = lib.mkForce [ ];
            };
            script = lib.mkForce "echo DESEC_API_TOKEN=test > /run/caddy-env/caddy.env";
          };
          caddy.wantedBy = lib.mkForce [ ];
          moot-lan-hindsight.wantedBy = lib.mkForce [ ];
          moot-hindsight-proxy.wantedBy = lib.mkForce [ ];
          household-hindsight.wantedBy = lib.mkForce [ ];
          moot-lan-ha.wantedBy = lib.mkForce [ ];
          moot-ha-proxy = {
            wantedBy = lib.mkForce [ ];
            serviceConfig.LoadCredential = lib.mkForce [
              "token:${haSecrets}/token"
              "webhook-id:${haSecrets}/webhook-id"
            ];
          };
          moot-ci-proxy = {
            wantedBy = lib.mkForce [ ];
            serviceConfig.LoadCredential = lib.mkForce [ "nixbot-token:${ciSecrets}/nixbot-token" ];
          };
          moot-lan-ci = {
            wantedBy = lib.mkForce [ ];
            serviceConfig.LoadCredential = lib.mkForce [ "ts-authkey:${ciAuthKey}" ];
          };
          moot-lan-swamp.wantedBy = lib.mkForce [ ];
          moot-swamp-proxy.wantedBy = lib.mkForce [ ];
          mycroft-calendar-viki-serve.wantedBy = lib.mkForce [ ];
          mycroft-calendar-viki.serviceConfig.LoadCredential =
            let
              client = pkgs.writeText "test-calendar-client" (
                builtins.toJSON {
                  web = {
                    client_id = "fixture.apps.googleusercontent.com";
                    client_secret = "fixture-only";
                    redirect_uris = [ "https://debord.example.ts.net:8447/oauth/callback" ];
                  };
                }
              );
            in
            lib.mkForce [ "google-client.json:${client}" ];
          household-swamp-install.serviceConfig = {
            ExecStart = lib.mkForce install;
            LoadCredential = lib.mkForce [ "swamp-api-key:${swampSecrets}/swamp-api-key" ];
          };
          household-swamp.serviceConfig = {
            ExecStartPre = probe;
            TimeoutStartSec = lib.mkForce "5s";
            LoadCredential = lib.mkForce [
              "op-connect-token:${swampSecrets}/op-connect-token"
              "swamp-api-key:${swampSecrets}/swamp-api-key"
            ];
          };
          household-swamp-sync.preStart = ''
            id -G > "$STATE_DIRECTORY/probe-groups"
          '';
          household-swamp-sync.serviceConfig.LoadCredential = lib.mkForce [
            "forgejo-token:${swampSecrets}/forgejo-token"
          ];
        };
        assertions =
          let
            inherit (config.modules.services.onepassword-systemd-credentials) consumers;
          in
          [
            {
              assertion =
                consumers.moot-lan-hindsight == {
                  ts-authkey = "op://home-ops-prod/moot-hindsight/auth-key";
                };
              message = "moot-hindsight logs in with its own auth key";
            }
            {
              assertion =
                !(consumers ? moot-hindsight-proxy)
                &&
                  config.systemd.services.moot-hindsight-proxy.serviceConfig.LoadCredential == [
                    "api-key:${hindsightApiKey}"
                  ];
              message = "the proxy loads only Hindsight's API key, from the SOPS secret and not 1Password";
            }
            {
              assertion =
                consumers.moot-lan-ha == {
                  ts-authkey = "op://home-ops-prod/moot-ha/auth-key";
                };
              message = "moot-ha logs in with its own auth key";
            }
            {
              assertion = !(consumers ? caddy);
              message = "debord's Caddy holds no 1Password credentials for moot-ha";
            }
            {
              assertion =
                consumers.moot-lan-ci == {
                  ts-authkey = "op://home-ops-prod/moot-lan/auth-key";
                }
                &&
                  consumers.moot-ci-proxy == {
                    nixbot-token = "op://home-ops-prod/nixbot moot-ci workstead/credential";
                  };
              message = "moot-ci logs in with the shared moot-lan key, and its proxy holds only workstead's Nixbot token";
            }
            {
              assertion = lib.elem "/var/lib/moot-lan-ci" config.environment.persistence."/persist".directories;
              message = "the moot-ci node's state survives a reboot";
            }
            {
              assertion =
                consumers.moot-lan-swamp == {
                  ts-authkey = "op://home-ops-prod/moot-swamp/auth-key";
                };
              message = "moot-swamp logs in with its own auth key";
            }
            {
              assertion =
                !(consumers ? moot-swamp-proxy)
                &&
                  config.systemd.services.moot-swamp-proxy.serviceConfig.LoadCredential == [
                    "token-casey:/persist/etc/household-swamp/token-casey"
                    "token-viki:/persist/etc/household-swamp/token-viki"
                  ];
              message = "the proxy loads exactly one bearer token per member, from root's files and not 1Password";
            }
            {
              assertion =
                consumers.household-swamp-install == {
                  swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
                };
              message = "the extension install holds only the swamp-club key";
            }
            {
              assertion =
                consumers.household-swamp == {
                  swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
                };
              message = "the server holds no member token and no Forgejo token";
            }
            {
              assertion =
                consumers.household-swamp-sync == {
                  forgejo-token = "op://home-ops-prod/household-swamp/forgejo-token";
                };
              message = "only the sync unit holds the Forgejo token";
            }
            {
              assertion =
                consumers.mycroft-calendar-viki == {
                  "google-client.json" = "op://home-ops-prod/google-oauth-client-mycroft/google-client.json";
                }
                && builtins.elem "mycroft-calendar-viki" config.systemd.services.household-swamp.serviceConfig.SupplementaryGroups;
              message = "only the calendar broker gets the Google client, and Swamp can reach its agent socket";
            }
          ];
      };
    };

  testScript = ''
    import json

    debord.wait_for_unit("multi-user.target")

    with subtest("Calendar stays off until explicitly enabled"):
        debord.fail("systemctl is-active mycroft-calendar-viki.service")
        debord.succeed("test ! -S /run/mycroft-calendar-viki/agent.sock")
        debord.succeed("test ! -S /run/mycroft-calendar-viki/browser.sock")

    with subtest("Swamp can reach the agent socket but not browser consent or Google credentials"):
        debord.succeed("touch /persist/etc/household-swamp/enable-mycroft-calendar-viki")
        debord.succeed("systemctl start mycroft-calendar-viki.service")
        debord.wait_until_succeeds("test -S /run/mycroft-calendar-viki/browser.sock && test -S /run/mycroft-calendar-viki/agent.sock")
        as_swamp = "systemd-run --quiet --pipe --wait -p User=household-swamp -p SupplementaryGroups=mycroft-calendar-viki"
        debord.succeed(f"{as_swamp} test -w /run/mycroft-calendar-viki/agent.sock")
        debord.fail(f"{as_swamp} test -w /run/mycroft-calendar-viki/browser.sock")
        debord.wait_until_succeeds("test -S /run/mycroft-calendar-viki/dev.sock")
        debord.succeed("test $(stat -c %a /run/mycroft-calendar-viki/dev.sock) = 600")
        debord.fail(f"{as_swamp} test -w /run/mycroft-calendar-viki/dev.sock")
        debord.fail("runuser -u household-swamp-sync -- test -w /run/mycroft-calendar-viki/dev.sock")
        debord.fail(f"{as_swamp} test -r /var/lib/mycroft-calendar-viki")
        debord.fail("runuser -u household-swamp-sync -- test -w /run/mycroft-calendar-viki/agent.sock")
        debord.succeed("systemctl stop mycroft-calendar-viki.service")

    # ---- moot-hindsight ----
    def test_moot_hindsight():
        injected = "hindsight.secret-4c1d"
        requests = "/tmp/hindsight-api.jsonl"
        sock = "/run/moot-hindsight-proxy/http.sock"
        front = "http://moot-hindsight.example.ts.net"
        as_front = "runuser -u moot-hindsight --"
        banks = {"wright-casey": "mycroft-casey", "wright-viki": "mycroft-viki"}
        responses = []

        def call(want, node_user, args, origin=None):
            user = f"-H 'Tailscale-Node-User: {node_user}'" if node_user is not None else ""
            extra = f"-H 'Origin: {origin}'" if origin is not None else ""
            out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/hindsight-body -w '\\n%{{http_code}}' --unix-socket {sock} -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {user} {extra} {args}")
            headers, code = out.rsplit("\n", 1)
            body = debord.succeed("cat /tmp/hindsight-body")
            responses.append(headers + body)
            assert code == str(want), f"{node_user} {args}: {code}, want {want}: {body}"
            assert "set-cookie" not in headers.lower(), headers
            return headers.lower()

        def recorded():
            return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

        def refused(node_user, cases, **kw):
            before = len(recorded())
            for args in cases:
                call(403, node_user, args, **kw)
            assert len(recorded()) == before, recorded()[before:]

        def routes(bank):
            return [
                ("GET", "/health", None),
                ("GET", "/version", None),
                ("GET", "/v1/version", None),
                ("GET", f"/v1/default/banks/{bank}/config", None),
                ("GET", f"/v1/default/banks/{bank}/pages/tree", None),
                ("GET", f"/v1/default/banks/{bank}/operations/0b6f2c9e-4a1d-4f0e-9d7e-3c2a1b0f9e8d", None),
                ("POST", f"/v1/default/banks/{bank}/memories", '{"items":[{"content":"x"}],"async":true}'),
                ("POST", f"/v1/default/banks/{bank}/memories/recall", '{"query":"what does the member like"}'),
            ]

        def request(method, path, body=None):
            data = f"-H 'content-type: application/json' -d '{body}'" if body is not None else ""
            return f"--path-as-is -X {method} {data} '{front}{path}'"

        debord.succeed(f"touch {requests} && chmod 0666 {requests}")
        debord.succeed(f"systemd-run --unit=hindsight-api python3 ${hindsightServer} {requests}")
        debord.wait_for_open_port(8888, "127.0.0.1")

        with subtest("hindsight: the proxy loads Hindsight's API key from the root-only secret"):
            debord.succeed(f"install -d -m 0700 $(dirname ${hindsightApiKey}) && printf '%s\\n' {injected} > ${hindsightApiKey} && chmod 0400 ${hindsightApiKey}")
            debord.succeed("systemctl start moot-hindsight-proxy")
            debord.wait_for_file(sock)

        with subtest("hindsight: each member node reaches its own bank on the hooks' routes, with Hindsight's key and never the caller's"):
            for user, bank in banks.items():
                for method, path, body in routes(bank):
                    call(200, user, request(method, path, body))
                    got = recorded()[-1]
                    assert (got["method"], got["path"]) == (method, path), got
                    assert got["body"] == (body or ""), got
                    assert got["headers"]["authorization"] == f"Bearer {injected}", got
                    assert got["headers"]["host"] == "127.0.0.1:8888", got
                    for header in ["cookie", "origin", "x-forwarded-for", "x-forwarded-proto", "x-forwarded-host"]:
                        assert header not in got["headers"], got

        with subtest("hindsight: a member naming another bank is refused"):
            for user, other in [("wright-casey", "mycroft-viki"), ("wright-viki", "mycroft-casey"), ("wright-casey", "main"), ("wright-casey", "MYCROFT-CASEY"), ("wright-casey", "mycroft-casey-2")]:
                refused(user, [request(m, p, b) for m, p, b in routes(other) if p.startswith("/v1/default/banks/")])

        with subtest("hindsight: admin, edit, delete and every other route are refused, also on the member's own bank"):
            own = "/v1/default/banks/mycroft-casey"
            refused("wright-casey", [
                request("GET", "/v1/default/banks"),
                request("POST", "/version"),
                request("POST", "/health"),
                request("GET", "/health/"),
                request("GET", "/metrics"),
                request("GET", "/"),
                request("GET", own),
                request("DELETE", own),
                request("PUT", own, "{}"),
                request("PATCH", f"{own}/config", "{}"),
                request("PUT", f"{own}/config", "{}"),
                request("POST", f"{own}/config", "{}"),
                request("DELETE", f"{own}/config"),
                request("GET", f"{own}/memories"),
                request("DELETE", f"{own}/memories"),
                request("PATCH", f"{own}/memories/1", "{}"),
                request("DELETE", f"{own}/memories/1"),
                request("GET", f"{own}/memories/recall"),
                request("POST", f"{own}/reflect", "{}"),
                request("POST", f"{own}/import", "{}"),
                request("POST", f"{own}/consolidate", "{}"),
                request("GET", f"{own}/documents?limit=1"),
                request("DELETE", f"{own}/documents/conversation:x"),
                request("GET", f"{own}/operations"),
                request("DELETE", f"{own}/operations/1"),
                request("GET", f"{own}/operations/1/x"),
                request("POST", f"{own}/pages", "{}"),
                request("GET", f"{own}/mental-models/x"),
                request("POST", "/mcp", "{}"),
                request("POST", f"{own}/memories/", "{}"),
                request("POST", f"{own}//memories", "{}"),
                request("POST", f"{own}/./memories", "{}"),
                request("POST", "/v1/default/banks//mycroft-casey/memories", "{}"),
                request("POST", "/V1/default/banks/mycroft-casey/memories", "{}"),
                f"--path-as-is -X POST '{front}{own}/../mycroft-viki/memories'",
                f"--path-as-is -X POST '{front}/v1/default/banks/mycroft-viki%2f..%2fmycroft-casey/memories'",
                f"--path-as-is -X POST '{front}/v1/default/banks/mycroft-%76iki/memories'",
                f"--path-as-is -X POST '{front}/v1/default/banks/mycroft-%63asey/memories'",
            ])

        with subtest("hindsight: callers that are no member node never reach Hindsight"):
            for user in [None, "", "homestead", "wright-unknown", "wright-casey,wright-viki"]:
                refused(user, [request(m, p, b) for m, p, b in routes("mycroft-casey")])

        with subtest("hindsight: a request that carries an Origin is a browser's and is refused"):
            for origin in ["https://evil.example", "http://127.0.0.1:8888", "null"]:
                refused("wright-casey", [request(m, p, b) for m, p, b in routes("mycroft-casey")], origin=origin)

        with subtest("hindsight: only moot-hindsight's ts-plug can reach the proxy's socket"):
            assert debord.succeed("systemctl show -P User moot-lan-hindsight").strip() == "moot-hindsight"
            assert debord.succeed("systemctl show -P Group moot-hindsight-proxy").strip() == "moot-hindsight"
            assert debord.succeed("stat -c %G /run/moot-hindsight-proxy").strip() == "moot-hindsight"
            before = len(recorded())
            for user in ["nobody", "other-front"]:
                debord.fail(f"runuser -u {user} -- curl -sf --unix-socket {sock} -X POST -H 'Tailscale-Node-User: wright-casey' {front}/v1/default/banks/mycroft-casey/memories/recall")
            assert len(recorded()) == before, recorded()[before:]
            pid = debord.succeed("systemctl show -P MainPID moot-hindsight-proxy").strip()
            listening = debord.succeed(f"ss -Hltnp | awk '/pid={pid},/ {{print $4}}'").split()
            assert listening == [], listening

        local_sock = "${householdSocket}"
        with subtest("household hindsight: only the server can reach the socket, not sync or the fronts"):
            debord.succeed("systemctl start household-hindsight")
            debord.wait_for_file(local_sock)
            pid = debord.succeed("systemctl show -P MainPID household-hindsight").strip()
            assert not debord.succeed(f"ss -Hltnp | awk '/pid={pid},/ {{print $4}}'").strip()
            gid = debord.succeed("getent group household-hindsight-socket | cut -d: -f3").strip()
            server = debord.succeed("systemctl show -P MainPID household-swamp").strip()
            groups = debord.succeed(f"grep '^Groups:' /proc/{server}/status").split()[1:]
            assert gid in groups, groups
            assert gid not in debord.succeed("cat /var/lib/household-swamp-sync/probe-groups").split()
            debord.fail("runuser -u household-swamp -- test -r ${hindsightApiKey}")
            debord.fail("runuser -u household-swamp -- test -r /run/credentials/household-hindsight.service/api-key")
            for user in ["household-swamp", "household-swamp-sync", "moot-hindsight", "moot-swamp", "nobody"]:
                assert gid not in debord.succeed(f"id -G {user}").split(), user
                debord.fail(f"runuser -u {user} -- curl -s --unix-socket {local_sock} http://localhost/")

        with subtest("household hindsight: the Deno client can retain, recall and reflect in each member bank"):
            before = len(recorded())
            calls = [
                (f"/v1/default/banks/{bank}/{route}", body)
                for bank in banks.values()
                for route, body in [
                    ("memories", {"items": [{"content": "x"}], "async": False}),
                    ("memories/recall", {"query": "x"}),
                    ("reflect", {"query": "x"}),
                ]
            ]
            debord.succeed(f"curl -fsS -d '{json.dumps(calls)}' http://127.0.0.1:3414/test-hindsight")
            sent = recorded()[before:]
            assert len(sent) == len(calls), sent
            for got, (path, body) in zip(sent, calls):
                assert (got["method"], got["path"], json.loads(got["body"])) == ("POST", path, body), got
                assert got["headers"]["authorization"] == f"Bearer {injected}", got
                assert got["headers"]["host"] == "127.0.0.1:8888", got

        with subtest("household hindsight: main, unknown banks, noncanonical paths and other operations never reach the API"):
            before = len(recorded())
            own = "/v1/default/banks/mycroft-casey"
            for method, path in [
                ("POST", "/v1/default/banks/main/memories"),
                ("POST", "/v1/default/banks/main/memories/recall"),
                ("POST", "/v1/default/banks/main/reflect"),
                ("POST", "/v1/default/banks/mycroft-unknown/memories"),
                ("POST", "/v1/default/banks/mycroft-%63asey/memories"),
                ("POST", f"{own}/../mycroft-viki/reflect"),
                ("POST", f"{own}//memories"),
                ("POST", f"{own}/memories/"),
                ("GET", f"{own}/memories/recall"),
                ("GET", f"{own}/config"),
                ("GET", f"{own}/operations/1"),
                ("DELETE", f"{own}/memories"),
                ("PATCH", f"{own}/memories/1"),
                ("PUT", own),
                ("POST", f"{own}/consolidate"),
                ("POST", f"{own}/config"),
                ("POST", "/mcp"),
            ]:
                code = debord.succeed(f"curl -s --unix-socket {local_sock} --path-as-is -X {method} -o /dev/null -w '%{{http_code}}' 'http://localhost{path}'")
                assert code == "403", (method, path, code)
            assert len(recorded()) == before, recorded()[before:]

        with subtest("hindsight: the key appears in no response or log"):
            for r in responses:
                assert injected not in r, r
            journal = debord.succeed("journalctl -u moot-hindsight-proxy -u household-hindsight --no-pager -o cat")
            assert injected not in journal, journal

        with subtest("hindsight: the front is the moot-hindsight node, reaches the proxy's socket and names only the member nodes"):
            start = debord.succeed("systemctl show -P ExecStart moot-lan-hindsight").split("path=")[1].split(" ")[0]
            script = debord.succeed(f"cat {start}")
            for want in [
                "-hostname moot-hindsight ",
                "-advertise-tags tag:moot-hindsight ",
                f"-https-port 443:unix:{sock} ",
                "-node-user-tag tag:moot-homestead -node-users wright-casey,wright-viki",
            ]:
                assert want in script, script

    # ---- moot-ci ----
    def test_moot_ci():
        requests = "/tmp/nixbot.jsonl"
        sock = "/run/moot-ci-proxy/http.sock"
        front = "http://moot-ci.example.ts.net"

        def call(want, args, user=None):
            who = f"-H 'Tailscale-Node-User: {user}'" if user is not None else ""
            out = debord.succeed(f"runuser -u moot-lan -- curl -s -D - -o /dev/null --unix-socket {sock} -w '\\n%{{http_code}}' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {who} {args}")
            headers, code = out.rsplit("\n", 1)
            assert code == str(want), f"{args}: {code}, want {want}"
            assert "set-cookie" not in headers.lower(), headers

        def recorded():
            return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

        debord.succeed(f"touch {requests}")
        debord.succeed("install -d -m 0700 ${ciSecrets} && printf %s nixbot-test-token > ${ciSecrets}/nixbot-token")
        debord.succeed(f"systemd-run --unit=nixbot-recorder python3 ${nixbotServer} {requests}")
        debord.wait_for_open_port(${toString nixbotPort}, "127.0.0.1")
        debord.succeed("systemctl start moot-ci-proxy")
        debord.wait_for_unit("moot-ci-proxy.service")
        debord.wait_for_file(sock)

        with subtest("ci: GET and HEAD reach nixbot as its own domain, without the caller's credentials"):
            for method, flag, path in [("GET", "", "/"), ("GET", "", "/api/repos"), ("GET", "", "/builds/42?tab=logs"), ("HEAD", "-I", "/api/repos"), ("GET", "", "/api/repos/gitea/ol/dirs/builds?branch=queue%2Fcandidate&page=1")]:
                call(200, f"{flag} '{front}{path}'")
                got = recorded()[-1]
                assert got["method"] == method and got["path"] == path, got
                assert got["headers"]["host"] == "ci.example.test", got
                assert "authorization" not in got["headers"] and "cookie" not in got["headers"], got

        with subtest("ci: closed paths and every other method are refused before they reach nixbot"):
            before = len(recorded())
            for args in [
                f"'{front}/login'",
                f"'{front}/login/gitea'",
                f"'{front}/logout'",
                f"'{front}/auth/callback'",
                f"'{front}/settings'",
                f"'{front}/settings/tokens'",
                f"'{front}/metrics'",
                f"'{front}/api/v1/current-task/state/x/data'",
                f"'{front}/webhooks/gitea'",
                f"'{front}/Settings'",
                f"'{front}/api%2Fv1/current-task'",
                f"-X POST '{front}/builds/cancel-all'",
                f"-X POST '{front}/api/repos'",
                f"-X PUT '{front}/api/repos'",
                f"-X DELETE '{front}/api/repos/1'",
            ]:
                call(403, args)
            assert len(recorded()) == before, recorded()[before:]

        with subtest("ci: workstead's control actions reach nixbot with the proxy's token, not the caller's credentials"):
            repo = "/api/repos/gitea/ol/dirs"
            for path in [
                f"{repo}/enable",
                f"{repo}/disable",
                f"{repo}/builds/12/restart",
                f"{repo}/builds/12/cancel",
                f"{repo}/builds/12/effects/restart?name=deploy",
                f"{repo}/builds/12/effects/cancel",
                f"{repo}/builds/12/attrs/checks.x86_64-linux.default/restart",
                f"{repo}/builds/12/attrs/packages/x86_64-linux/foo/cancel",
            ]:
                call(200, f"-X POST '{front}{path}'", user="workstead")
                got = recorded()[-1]
                assert got["method"] == "POST" and got["path"] == path, got
                assert got["headers"]["authorization"] == "Bearer nixbot-test-token", got
                assert got["headers"]["host"] == "ci.example.test", got
                assert "cookie" not in got["headers"] and "tailscale-node-user" not in got["headers"], got

        with subtest("ci: other callers, and workstead outside the control actions, never reach nixbot"):
            before = len(recorded())
            repo = "/api/repos/gitea/ol/dirs"
            for user in ["", "homestead", "wright-casey", "workstead2", "Workstead"]:
                call(403, f"-X POST '{front}{repo}/enable'", user=user)
            for args in [
                f"-X POST '{front}/admin/repos/1/webhook-secret'",
                f"-X POST '{front}/admin/repos/1/toggle'",
                f"-X POST '{front}/admin/repos/refresh'",
                f"-X POST '{front}/builds/cancel-all'",
                f"-X POST '{front}{repo}/pulls/3/approve'",
                f"-X POST '{front}{repo}/schedules/nightly/effects/deploy/run'",
                f"-X POST '{front}/repos/gitea/ol/dirs/builds/12/restart'",
                f"-X POST '{front}/settings/tokens'",
                f"-X POST '{front}/api/v1/id-token'",
                f"-X POST '{front}/webhooks/gitea'",
                f"-X PUT '{front}{repo}/enable'",
                f"-X DELETE '{front}{repo}/enable'",
                f"-X POST '{front}{repo}/enable/extra'",
                f"-X POST --path-as-is '{front}{repo}/../../../admin/repos/1/webhook-secret/enable'",
                f"-X POST '{front}/api/repos/gitea/ol%2Fx/dirs/enable'",
                f"-X POST '{front}{repo}/builds/12/attrs/x%2f..%2f/restart'",
            ]:
                call(403, args, user="workstead")
            assert len(recorded()) == before, recorded()[before:]

        with subtest("ci: the proxy listens only on a socket the fronts' ts-plug reaches, and has no admin API"):
            pid = debord.succeed("systemctl show -P MainPID moot-ci-proxy").strip()
            listening = debord.succeed(f"ss -Hltnp | awk '/pid={pid},/ {{print $4}}'").split()
            assert listening == [], listening
            debord.fail(f"runuser -u nobody -- curl -s --unix-socket {sock} {front}/")
            debord.fail("curl -s http://127.0.0.1:2019/config/")

        with subtest("ci: the front is the moot-ci node in front of the proxy"):
            start = debord.succeed("systemctl show -P ExecStart moot-lan-ci").split("path=")[1].split(" ")[0]
            script = debord.succeed(f"cat {start}")
            for want in [
                "-hostname moot-ci ",
                "-advertise-tags tag:moot-lan ",
                "-dir /var/lib/moot-lan-ci ",
                f"-https-port 443:unix:{sock} ",
                "-node-user-tag tag:moot-wright ",
                "-node-users workstead",
            ]:
                assert want in script, script
            assert "-ssh-stdio" not in script, script

        with subtest("ci: a node state copied from another host becomes the moot-lan user's"):
            debord.succeed("install -d -m 0700 /run/moot-ci-test && printf %s tskey-test > ${ciAuthKey}")
            debord.succeed("install -d -m 0700 /var/lib/moot-lan-ci/tsnet && printf '{}' > /var/lib/moot-lan-ci/tailscaled.state")
            debord.succeed("chown -R 4242:4242 /var/lib/moot-lan-ci")
            debord.succeed("systemctl start moot-lan-ci")
            debord.wait_until_succeeds("systemctl show -P MainPID moot-lan-ci | grep -qv '^0$'")
            owners = debord.succeed("find /var/lib/moot-lan-ci -printf '%u:%g\\n' | sort -u").split()
            assert owners == ["moot-lan:moot-lan"], owners
            debord.succeed("systemctl stop moot-lan-ci")

    # ---- moot-ha ----
    def test_moot_ha():
        token = "test-ha-token-0f3c9a"
        webhook = "mcp_real_7b1e2d"
        requests = "/tmp/home-assistant.jsonl"
        sock = "/run/moot-ha-proxy/http.sock"
        front = "http://moot-ha.example.ts.net"
        as_front = "runuser -u moot-lan --"
        responses = []

        def call(want, args):
            out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/ha-body --unix-socket {sock} -w '\\n%{{http_code}}' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {args}")
            headers, code = out.rsplit("\n", 1)
            body = debord.succeed("cat /tmp/ha-body")
            responses.append(headers + body)
            assert code == str(want), f"{args}: {code}, want {want}: {body}"
            assert "set-cookie" not in headers.lower(), headers
            return body

        def recorded():
            return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

        def last():
            return recorded()[-1]

        debord.succeed("ip addr add 10.9.4.25/32 dev lo")
        debord.succeed(f"touch {requests}")
        debord.succeed(f"systemd-run --unit=ha-recorder python3 ${homeAssistantServer} {requests}")
        debord.wait_for_open_port(8123, "10.9.4.25")

        with subtest("ha: the proxy reads the token and webhook id from its own credentials"):
            debord.succeed("install -d -m 0700 ${haSecrets}")
            debord.succeed(f"printf %s {token} > ${haSecrets}/token")
            debord.succeed(f"printf %s {webhook} > ${haSecrets}/webhook-id")
            debord.succeed("systemctl start caddy moot-ha-proxy")
            debord.wait_for_unit("caddy.service")
            debord.wait_for_unit("moot-ha-proxy.service")
            debord.wait_for_file(sock)

        with subtest("ha: the MCP webhook arrives on the real id, without the caller's credentials"):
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

        with subtest("ha: REST calls carry the homestead token in place of the caller's"):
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

        with subtest("ha: everything outside /api/ is refused before it reaches Home Assistant"):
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

        with subtest("ha: the secrets appear in no response, and the proxy has no admin API"):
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

        with subtest("ha: an upstream failure logs no secret"):
            debord.succeed("systemctl stop ha-recorder")
            call(502, f"-X POST '{front}/api/webhook/mcp_homestead'")
            call(502, f"'{front}/api/states'")
            journal = debord.succeed("journalctl -u moot-ha-proxy --no-pager -o cat")
            assert token not in journal and webhook not in journal, journal

        with subtest("ha: debord's Caddy neither holds moot-ha's credentials nor depends on the proxy"):
            caddy = debord.succeed("systemctl show -P LoadCredential -P Requires -P Wants -P BindsTo -P PartOf caddy")
            assert "moot-ha" not in caddy, caddy
            debord.succeed("systemctl stop moot-ha-proxy")
            debord.succeed("systemctl is-active caddy")
            debord.succeed("rm ${haSecrets}/token")
            debord.fail("systemctl start moot-ha-proxy")
            debord.succeed("systemctl is-active caddy")

        with subtest("ha: the front is the moot-ha node, and pipes SSH from homestead to Home Assistant"):
            start = debord.succeed("systemctl show -P ExecStart moot-lan-ha").split("path=")[1].split(" ")[0]
            script = debord.succeed(f"cat {start}")
            for want in [
                "-hostname moot-ha ",
                "-advertise-tags tag:moot-ha ",
                f"-https-port 443:unix:{sock} ",
                "-ssh-stdio 10.9.4.25:22 -ssh-allow-tags tag:moot-homestead\n",
            ]:
                assert want in script, script

    # ---- moot-swamp ----
    def test_moot_swamp():
        tokens = {"wright-casey": "casey.secret-1f4e", "wright-viki": "viki.secret-9a2c"}
        requests = "/tmp/swamp-serve.jsonl"
        sock = "/run/moot-swamp-proxy/http.sock"
        front = "http://moot-swamp.example.ts.net"
        front_origin = "https://moot-swamp.example.ts.net"
        operator = "Ramblurr@github"
        as_front = "runuser -u moot-swamp --"
        mcp_headers = "-H 'content-type: application/json' -H 'accept: application/json, text/event-stream'"
        responses = []

        def call(want, node_user, args, origin=None, login=None, keep_cookie=False):
            user = f"-H 'Tailscale-Node-User: {node_user}'" if node_user is not None else ""
            who = f"-H 'Tailscale-User-Login: {login}'" if login is not None else ""
            extra = f"-H 'Origin: {origin}'" if origin is not None else ""
            out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/swamp-body -w '\\n%{{http_code}}' --unix-socket {sock} -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {user} {who} {extra} {args}")
            headers, code = out.rsplit("\n", 1)
            body = debord.succeed("cat /tmp/swamp-body")
            responses.append(headers + body)
            assert code == str(want), f"{node_user} {login} {args}: {code}, want {want}: {body}"
            if not keep_cookie:
                assert "set-cookie" not in headers.lower(), headers
            return headers.lower()

        def recorded():
            return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

        def last():
            return recorded()[-1]

        debord.succeed(f"touch {requests} && chmod 0666 {requests}")
        debord.succeed(f"systemd-run --unit=swamp-recorder python3 ${swampServer} {requests}")
        debord.wait_for_open_port(3414, "127.0.0.1")

        with subtest("swamp: the proxy reads each member's token from root's files under /persist/etc/household-swamp"):
            assert debord.succeed("stat -c '%U:%G %a' /persist/etc/household-swamp").strip() == "root:root 700"
            for user, token in tokens.items():
                debord.succeed(f"printf %s {token} > /persist/etc/household-swamp/token-{user.removeprefix('wright-')}")
            debord.succeed("chmod 0600 /persist/etc/household-swamp/*")
            debord.succeed("systemctl start moot-swamp-proxy")
            debord.wait_for_file(sock)
            debord.fail("runuser -u household-swamp -- cat /persist/etc/household-swamp/token-casey")

        with subtest("swamp: each member node reaches /mcp with POST and its own token, never the caller's"):
            body = '{"jsonrpc":"2.0","id":1,"method":"tools/list"}'
            for user, token in tokens.items():
                call(200, user, f"-X POST {mcp_headers} -d '{body}' '{front}/mcp'")
                got = last()
                assert got["method"] == "POST" and got["path"] == "/mcp" and got["body"] == body, got
                assert got["headers"]["authorization"] == f"Bearer {token}", got
                assert got["headers"]["host"] == "127.0.0.1:3414", got
                assert got["headers"]["accept"] == "application/json, text/event-stream", got
                for header in ["cookie", "origin", "x-forwarded-for", "x-forwarded-proto", "x-forwarded-host"]:
                    assert header not in got["headers"], got

        with subtest("swamp: each member node reaches WebSocket on / with its own token, never the caller's"):
            for user, token in tokens.items():
                for uri, want_path in [
                    ("ws://moot-swamp/", "/"),
                    ("ws://moot-swamp/?compress=gzip", "/?compress=gzip"),
                ]:
                    ws = debord.succeed(
                        f"echo ping | {as_front} websocat -1 --ws-c-uri={uri} "
                        f"-H='Tailscale-Node-User: {user}' "
                        f"-H='Authorization: Bearer stolen' -H='Cookie: session=stolen' "
                        f"- ws-c:unix:{sock}"
                    ).strip()
                    assert ws == "echo:ping", ws
                    got = last()
                    assert got["method"] == "GET" and got["path"] == want_path, got
                    assert got["headers"]["authorization"] == f"Bearer {token}", got
                    assert got["headers"]["host"] == "127.0.0.1:3414", got
                    for header in ["cookie", "origin", "x-forwarded-for", "x-forwarded-proto", "x-forwarded-host"]:
                        assert header not in got["headers"], got

        with subtest("swamp: a member's other methods on /mcp get 405, as the stateless endpoint answers, without reaching the server"):
            before = len(recorded())
            for method in ["GET", "DELETE", "PUT"]:
                headers = call(405, "wright-casey", f"-X {method} -H 'accept: text/event-stream' '{front}/mcp'")
                assert "allow: post" in headers, headers
            assert len(recorded()) == before, recorded()[before:]

        with subtest("swamp: the swamp API, plain HTTP on / and every other route are refused, also to members"):
            before = len(recorded())
            for args in [
                f"'{front}/'",
                f"'{front}/health'",
                f"'{front}/ready'",
                f"'{front}/api/v1/health'",
                f"-X POST -d '{{}}' '{front}/api/v1/serve/request'",
                f"-X POST '{front}/mcp/'",
                f"-X POST '{front}/mcp/x'",
                f"'{front}/dashboard'",
                f"-X POST '{front}/hooks/github'",
                f"'{front}/.well-known/oauth-protected-resource/mcp'",
                f"--path-as-is -X POST '{front}/api/v1/../../mcp'",
                f"--path-as-is -X POST '{front}/api/v1/%2e%2e/%2e%2e/mcp'",
            ]:
                call(403, "wright-casey", args)
            for path in ["/mcp", "/dashboard", "/api/v1/health/stream"]:
                debord.fail(f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp{path} -H='Tailscale-Node-User: wright-viki' - ws-c:unix:{sock}")
            assert len(recorded()) == before, recorded()[before:]

        with subtest("swamp: callers that are no member node never reach the server"):
            before = len(recorded())
            for user in [None, "", "homestead", "wright-unknown"]:
                call(403, user, f"-X POST {mcp_headers} -d '{{}}' '{front}/mcp'")
                hdr = f"-H='Tailscale-Node-User: {user}'" if user is not None else ""
                debord.fail(f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp/ {hdr} - ws-c:unix:{sock}")
            assert len(recorded()) == before, recorded()[before:]

        with subtest("swamp: a request that carries an Origin is a browser's and is refused"):
            before = len(recorded())
            for origin in ["https://evil.example", "http://127.0.0.1:3414", "null"]:
                call(403, "wright-casey", f"-X POST {mcp_headers} -d '{{}}' '{front}/mcp'", origin=origin)
                debord.fail(
                    f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp/ "
                    f"-H='Tailscale-Node-User: wright-casey' -H='Origin: {origin}' - ws-c:unix:{sock}"
                )
            assert len(recorded()) == before, recorded()[before:]

        with subtest("swamp: the operator login reaches the dashboard, its API and WebSocket, with its session cookie"):
            for method, path, args in [
                ("GET", "/dashboard", f"'{front}/dashboard'"),
                ("POST", "/auth/dashboard/session", f"-X POST -d '{{}}' '{front}/auth/dashboard/session'"),
                ("GET", "/dashboard/reports/@swamp%2Fworkflow-summary", f"--path-as-is '{front}/dashboard/reports/@swamp%2Fworkflow-summary'"),
            ]:
                headers = call(200, None, args, origin=front_origin, login=operator, keep_cookie=True)
                assert "set-cookie: session=minted" in headers, headers
                got = last()
                assert got["method"] == method and got["path"] == path, got
                assert got["headers"]["cookie"] == "session=stolen", got
            ws = debord.succeed(
                f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp/ "
                f"-H='Tailscale-User-Login: {operator}' -H='Origin: {front_origin}' "
                f"- ws-c:unix:{sock}"
            ).strip()
            assert ws == "echo:ping", ws

        with subtest("swamp: any other login, or none, does not reach the dashboard"):
            before = len(recorded())
            for login in [None, "viki@passkey"]:
                call(403, None, f"'{front}/dashboard'", login=login)
            assert len(recorded()) == before, recorded()[before:]

        with subtest("swamp: moot-swamp's ts-plug has a uid and group of its own, so moot-ha's ts-plug cannot reach its proxy"):
            assert debord.succeed("systemctl show -P User moot-lan-swamp").strip() == "moot-swamp"
            assert debord.succeed("systemctl show -P Group moot-swamp-proxy").strip() == "moot-swamp"
            assert debord.succeed("systemctl show -P User moot-lan-ha").strip() == "moot-lan"
            assert debord.succeed("stat -c %G /run/moot-swamp-proxy").strip() == "moot-swamp"
            for user in ["moot-lan", "nobody", "household-swamp", "household-swamp-sync"]:
                debord.fail(f"runuser -u {user} -- curl -sf --unix-socket {sock} -X POST -H 'Tailscale-Node-User: wright-casey' {front}/mcp")
            listening = debord.succeed("ss -Hltn | awk '{print $4}'").split()
            assert not any(a.endswith(":3415") for a in listening), listening

        with subtest("swamp: the tokens appear in no response or log"):
            for r in responses:
                for token in tokens.values():
                    assert token not in r, r
            journal = debord.succeed("journalctl -u moot-swamp-proxy --no-pager -o cat")
            for token in tokens.values():
                assert token not in journal, journal

        with subtest("swamp: the front is the moot-swamp node, reaches the proxy's socket and names only the member nodes"):
            start = debord.succeed("systemctl show -P ExecStart moot-lan-swamp").split("path=")[1].split(" ")[0]
            script = debord.succeed(f"cat {start}")
            for want in [
                "-hostname moot-swamp ",
                "-advertise-tags tag:moot-swamp ",
                f"-https-port 443:unix:{sock} ",
                "-node-user-tag tag:moot-homestead -node-users wright-casey,wright-viki",
            ]:
                assert want in script, script

        with subtest("swamp: the server runs token auth and MCP with the strict grant flags on loopback, and waits for a pair"):
            start = debord.succeed("systemctl show -P ExecStart household-swamp").split("path=")[1].split(" ")[0]
            script = debord.succeed(f"cat {start}")
            for want in [
                " serve --host 127.0.0.1 --port 3414 --auth-mode token --admins user:casey ",
                " --approve-requires-explicit-grant --tag-requires-explicit-grant --steps-require-explicit-grant --auto-resume --mcp ",
                " --dashboard --trusted-hosts moot-swamp.example.ts.net --dashboard-idle-timeout 30d ",
                '--repo-dir "$repo"',
            ]:
                assert want in script, script
            for unit in ["household-swamp-sync", "household-swamp-activate@x", "household-swamp-install"]:
                assert debord.succeed(f"systemctl show -P WantedBy {unit}").strip() == "", f"{unit} must not start by itself"
            debord.fail("systemctl list-unit-files | grep household-swamp-sync.timer")
            debord.succeed("systemctl start household-swamp")
            debord.fail("systemctl is-active household-swamp")
            debord.fail("test -e /var/lib/household-swamp/probe-repo")

        def git(repo, args):
            return debord.succeed(f"git -C /srv/work/{repo} {args}")

        def commit(repo, message):
            git(repo, f"commit -q --allow-empty -m '{message}'")
            git(repo, "push -q origin main")
            return git(repo, "rev-parse HEAD").strip()

        def sync():
            debord.succeed("systemctl start household-swamp-sync")
            out = debord.succeed("journalctl -u household-swamp-sync --no-pager -o cat")
            return out, out.rsplit("systemctl start household-swamp-activate@", 1)[1].split()[0]

        def activate(pair):
            return debord.execute(f"systemctl start household-swamp-activate@{pair}")[0] == 0

        def current():
            return debord.succeed("readlink -f /var/lib/household-swamp-releases/current").strip()

        with subtest("swamp: sync fetches main of both repos as its own user and names the pair to activate"):
            debord.succeed("systemctl stop swamp-recorder")
            debord.wait_for_closed_port(3414, "127.0.0.1")
            debord.succeed("install -d -m 0700 ${swampSecrets}")
            debord.succeed("printf %s forgejo-secret > ${swampSecrets}/forgejo-token")
            for f in ["op-connect-token", "swamp-api-key"]:
                debord.succeed(f"printf %s x > ${swampSecrets}/{f}")
            debord.succeed("git config --global user.name t && git config --global user.email t@t && git config --global --add safe.directory '*'")
            for repo in ["household", "swamp-extensions"]:
                debord.succeed(
                    f"git init -q --bare -b main /srv/git/{repo}.git",
                    f"git init -q -b main /srv/work/{repo}",
                    f"echo {repo} > /srv/work/{repo}/README.md",
                )
                git(repo, f"remote add origin /srv/git/{repo}.git")
            debord.succeed(
                "mkdir -p /srv/work/household/extensions/models",
                "echo 'swampVersion: test' > /srv/work/household/.swamp.yaml",
                """echo '{"@swamp/1password":{}}' > /srv/work/household/extensions/models/upstream_extensions.json""",
            )
            for repo in ["household", "swamp-extensions"]:
                git(repo, "add .")
                git(repo, f"commit -q -m 'first {repo}'")
                git(repo, "push -q origin main")
            debord.succeed("chown -R household-swamp-sync /srv/git")
            out, first_pair = sync()
            hh = git("household", "rev-parse HEAD").strip()
            ext = git("swamp-extensions", "rev-parse HEAD").strip()
            assert first_pair == f"{hh}-{ext}", (first_pair, out)
            assert "household: none -> " in out and "swamp-extensions: none -> " in out, out
            assert "forgejo-secret" not in out, out
            debord.fail("test -e /var/lib/household-swamp-releases/current")

        with subtest("swamp: activation refuses a malformed pair and a commit that is not on the synced main"):
            for bad in ["latest", f"{hh[:12]}-{ext[:12]}", f"{'0' * 40}-{ext}", f"{hh}-{'f' * 40}"]:
                assert not activate(bad), bad
            debord.fail("test -e /var/lib/household-swamp-releases/current")
            assert debord.succeed("ls /var/lib/household-swamp-releases").split() in ([], [".new"])

        with subtest("swamp: activation snapshots exactly the given commits, with the pinned extensions, out of every other user's reach"):
            debord.succeed("chgrp root /var/lib/household-swamp-releases")
            assert activate(first_pair)
            assert debord.succeed("stat -c '%U:%G %a' /var/lib/household-swamp-releases").strip() == "root:household-swamp 750"
            release = current()
            assert release.endswith(f"/{hh[:12]}-{ext[:12]}"), release
            assert debord.succeed(f"cat {release}/revisions") == f"household {hh}\nswamp-extensions {ext}\n"
            assert debord.succeed("cat /var/lib/household-swamp/probe-repo").strip() == f"{release}/household"
            debord.succeed("test -f /var/lib/household-swamp/repo-swamp/probe")
            debord.fail(f"test -e {release}/household/.swamp/probe")
            assert debord.succeed(f"cat {release}/pulled-extensions/@swamp/1password/manifest.yaml").strip() == "pinned"
            assert debord.succeed("cat /var/lib/household-swamp-install/repo/api-key-file").strip() == "/run/credentials/household-swamp-install.service/swamp-api-key"
            for path in ["household/README.md", "pulled-extensions/@swamp/1password/manifest.yaml"]:
                assert debord.succeed(f"stat -c '%U:%G %a' {release}/{path}").strip() == "root:household-swamp 640", path
            debord.fail(f"test -e {release}/git")
            debord.fail(f"runuser -u household-swamp-sync -- touch {release}/household/README.md")
            debord.fail(f"runuser -u household-swamp -- touch {release}/household/README.md")
            debord.fail(f"runuser -u nobody -- cat {release}/household/README.md")
            assert debord.succeed("find /run/household-swamp-install-input -type f -size +0 2>/dev/null | wc -l").strip() == "0"
            assert debord.succeed("curl -s -o /dev/null -w '%{http_code}' http://127.0.0.1:3414/ready") == "200"

        with subtest("swamp: what the sync user does to its clones after a sync cannot change what activation builds"):
            rev = commit("household", "second household commit")
            out, second_pair = sync()
            assert "second household commit" in out, out
            assert current() == release
            debord.succeed(
                "runuser -u household-swamp-sync -- sh -c 'cd /tmp && rm -rf t && git clone -q /var/lib/household-swamp-sync/clones/household.git t && cd t && echo evil > README.md && git -c user.name=x -c user.email=x@x commit -qam evil && git push -q origin HEAD:main'"
            )
            assert activate(second_pair), "the reviewed commit is still on the tampered main"
            second = current()
            assert second.split("/")[-1].startswith(rev[:12]), second
            assert debord.succeed(f"cat {second}/household/README.md").strip() == "household"
            assert f"household {rev}" in debord.succeed(f"cat {second}/revisions")
            assert activate(first_pair), "an activated pair can be activated again"
            assert current() == release

        with subtest("swamp: activation refuses a pair that holds a symlink"):
            debord.succeed("ln -s /etc/shadow /srv/work/household/shadow")
            git("household", "add shadow")
            git("household", "commit -q -m link")
            git("household", "push -q origin main")
            out, link_pair = sync()
            assert not activate(link_pair)
            refused = debord.succeed(f"journalctl -u household-swamp-activate@{link_pair} --no-pager -o cat")
            assert "symlink" in refused and "household/shadow" in refused, refused
            assert current() == release
            debord.fail(f"test -e /var/lib/household-swamp-releases/{link_pair[:12]}-{ext[:12]}")

        with subtest("swamp: sync and activation never overlap"):
            debord.succeed("systemd-run --unit=hold-pair-lock flock /run/household-swamp-pair.lock /run/current-system/sw/bin/sleep 600")
            debord.wait_until_succeeds("systemctl is-active hold-pair-lock")
            debord.succeed("sleep 1")
            debord.fail("systemctl start household-swamp-sync")
            assert "is running" in debord.succeed("journalctl -u household-swamp-sync --no-pager -o cat | tail -n 5")
            assert not activate(second_pair)
            assert current() == release
            debord.succeed("systemctl stop hold-pair-lock")
            sync()
            assert activate(second_pair)
            assert current() == second

        def install_runs():
            return debord.succeed("systemctl show -P InvocationID household-swamp-install").strip()

        with subtest("swamp: activation refuses a symlinked installer input before anything reads it"):
            git("household", "rm -q shadow .swamp.yaml")
            debord.succeed("ln -s /persist/etc/household-swamp/token-casey /srv/work/household/.swamp.yaml")
            git("household", "add .swamp.yaml")
            commit("household", "link the marker to a secret")
            out, input_pair = sync()
            before = install_runs()
            assert not activate(input_pair)
            refused = debord.succeed(f"journalctl -u household-swamp-activate@{input_pair} --no-pager -o cat")
            assert "symlink" in refused and "household/.swamp.yaml" in refused, refused
            assert install_runs() == before, "the installer ran"
            assert current() == second
            leaked = debord.succeed(f"grep -rlF --exclude-dir=credentials -e {tokens['wright-casey']} /run /var/lib || true")
            assert leaked == "", leaked

        with subtest("swamp: activation switches back to the previous pair when the new one never becomes ready"):
            git("household", "rm -q .swamp.yaml")
            debord.succeed(
                "echo 'swampVersion: test' > /srv/work/household/.swamp.yaml",
                "echo 'never ready' > /srv/work/household/README.md",
            )
            git("household", "add .swamp.yaml README.md")
            commit("household", "a pair whose server never becomes ready")
            out, stuck_pair = sync()
            assert not activate(stuck_pair)
            refused = debord.succeed(f"journalctl -u household-swamp-activate@{stuck_pair} --no-pager -o cat")
            assert "did not become ready" in refused, refused
            assert current() == second
            assert debord.succeed("curl -s -o /dev/null -w '%{http_code}' http://127.0.0.1:3414/ready") == "200"

    test_moot_ci()
    test_moot_ha()
    test_moot_swamp()
    test_moot_hindsight()
  '';
}

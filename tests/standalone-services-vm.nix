{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  stablePkgs = import inputs.nixpkgs-stable {
    system = pkgs.stdenv.hostPlatform.system;
    overlays = import ../pkgs/default.nix inputs;
  };

  clientKey = "client-key-fixture";
  upstreamKey = "upstream-fixture";
  cliproxyDir = "/run/cliproxy-test";
  nbsp = builtins.fromJSON ''"\u00a0"'';
  separators = builtins.fromJSON ''"\u2028\u2029"'';
  cliproxyRefs = {
    "op://mootward/cliproxyapi/credential" = "client-key";
    "op://mootward/cliproxyapi/management-secret-unhashed" = "management";
    "op://mootward/cliproxyapi/empty-field" = "empty";
    "op://mootward/cliproxyapi/nbsp-field" = "nbsp";
    "op://mootward/cliproxyapi/sep-field" = "sep";
    "op://mootward/OpenRouter/credential" = "openrouter";
  };

  brokerConnectToken = "fake-connect-token";
  brokerConnectUrl = "https://op-connect.example.ts.net";
  fakeBrokerConnect = pkgs.writers.writePython3 "fake-connect" { flakeIgnore = [ "E501" ]; } ''
    import json
    import os
    import socketserver
    import sys
    from http.server import BaseHTTPRequestHandler

    VAULT = "vlt0000000000000000000000a"
    ITEMS = [
        {"id": "itm0000000000000000000000a", "title": "GitHub token",
         "category": "API_CREDENTIAL", "vault": {"id": VAULT},
         "fields": [{"id": "fld0000000000000000000000a", "label": "credential",
                     "type": "CONCEALED", "value": "ghp_fake_secret"}]},
    ]


    class Handler(BaseHTTPRequestHandler):
        def answer(self, status, body):
            data = json.dumps(body).encode()
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def log_message(self, *args):
            pass

        def do_GET(self):
            with open("/run/fake-connect/requests", "a") as log:
                log.write(self.path + "\n")
            if self.headers.get("Authorization") != "Bearer ${brokerConnectToken}":
                return self.answer(401, {"status": 401})
            if not self.path.startswith("${brokerConnectUrl}/"):
                return self.answer(502, {"status": 502})
            parts = self.path.removeprefix("${brokerConnectUrl}").split("?")[0].strip("/").split("/")
            if parts == ["v1", "vaults"]:
                return self.answer(200, [{"id": VAULT, "name": "Agents"}])
            if parts == ["v1", "vaults", VAULT, "items"]:
                return self.answer(200, [{k: v for k, v in i.items() if k != "fields"} for i in ITEMS])
            if len(parts) == 5 and parts[:4] == ["v1", "vaults", VAULT, "items"]:
                for i in ITEMS:
                    if i["id"] == parts[4]:
                        return self.answer(200, i)
            return self.answer(404, {"status": 404})


    socketserver.UnixStreamServer.allow_reuse_address = True
    server = socketserver.UnixStreamServer(sys.argv[1], Handler)
    os.chmod(sys.argv[1], 0o666)
    server.serve_forever()
  '';

  expectedBundle = "v1-c3532e5dd0cd3efd-initial";
  expectedDatasets = pkgs.writeText "expected-datasets" ''
    data1/replication/mali/test
  '';
  zreplIdentity = pkgs.writeText "identity" "test identity\n";
  zreplKnownHosts = pkgs.writeText "known-hosts" "receiver.example.invalid ssh-ed25519 TEST\n";
  fakeZreplSsh = pkgs.writeShellScriptBin "ssh" ''
    ${pkgs.glibc.bin}/bin/getent passwd "$(${pkgs.coreutils}/bin/id -u)" >/dev/null
    printf '%s\n' \
      'ZREPL_SNAPSHOT_V1 dataset=data1/replication/mali/test snapshot=data1/replication/mali/test@zrepl_test guid=1000 creation=2000' \
      'ZREPL_BOOTSTRAP_V1 initial=HEALTHY final=HEALTHY changed=0 bundle=${expectedBundle} reason=healthy validation=pass'
  '';
  reconciler = pkgs.writeShellApplication {
    name = "rsyncnet-zrepl-reconcile";
    runtimeInputs = [
      pkgs.coreutils
      fakeZreplSsh
      pkgs.gawk
      pkgs.gnugrep
    ];
    text = builtins.readFile ../scripts/rsyncnet-zrepl-reconcile/reconcile.sh;
  };

  fakeOp = pkgs.writeShellScriptBin "op" ''
    set -eu
    test "''${OP_CONNECT_TOKEN:-}" = runtime-bootstrap-token
    test "$1" = read
    test "$2" = --no-newline
    test "$3" = op://home-ops-prod/gatus/borgmatic_external_endpoint_token
    printf %s heartbeat-test-token
  '';

  getent = lib.getExe' pkgs.getent "getent";

  authorizedKeys = [ "ssh-ed25519 AAAATEST" ];
  staticSites = {
    preview = {
      domain = "preview.example.test";
      deployUser = "preview-publish";
      inherit authorizedKeys;
      spaFallback = true;
      cacheControlByMimeType = {
        "text/*" = "public, max-age=60";
        "text/html" = "public, max-age=0, must-revalidate";
        "text/css" = "public, max-age=120";
      };
      cacheControlByPath = {
        "/assets/*" = "public, max-age=31536000, immutable";
        "/assets/deep/*" = "public, max-age=300";
        "/assets/deep/config.json" = "no-store";
      };
    };
    other = {
      domain = "other.example.test";
      path = "/other/";
      inherit authorizedKeys;
      cacheControl = null;
      cacheControlByPath."/special.txt" = "no-store";
    };
    disabled = {
      enable = false;
      domain = "disabled.example.test";
      inherit authorizedKeys;
    };
  };
in
pkgs.testers.runNixOSTest {
  name = "standalone-services";
  node.specialArgs = { inherit inputs; };
  nodes.machine =
    { config, ... }:
    {
      imports = [
        inputs.sops-nix.nixosModules.sops
        inputs.impermanence.nixosModules.impermanence
        ../modules/motd.nix
        ../modules/services/cliproxy-api.nix
        ../modules/services/ts-broker.nix
        ../modules/services/databasus
        ../modules/services/podman.nix
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/site/gatus.nix
        ../modules/site/gatus-heartbeats.nix
        ../modules/site/gatus-heartbeats-onepassword.nix
        ../modules/zfs-attrs.nix
        ../modules/services/linux-voice-assistant.nix
        ../config/dnsdist-local-resolver.nix
        ../modules/services/static-sites.nix
      ];
      options = {
        virtualisation.quadlet.enable = lib.mkEnableOption "Quadlet";
        modules.boot.zfs.rootPool = lib.mkOption {
          type = lib.types.str;
          default = "rpool";
        };
        modules.services.caddy.routes = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
        repo.secrets = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
        site.net = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
      };
      config = {
        system.stateVersion = "26.05";
        networking.hostName = "dewey";
        networking.firewall.enable = false;
        networking.nameservers = lib.mkForce [ "127.0.0.1" ];
        services.resolved.enable = false;
        networking.hosts."127.0.0.1" = [
          "status.example.test"
          "preview.example.test"
          "other.example.test"
        ];
        site.net.mgmt.hosts4.onepassword-connect = [ "192.0.2.22" ];
        repo.secrets.global.domain.home = "example.test";
        virtualisation.cores = 4;
        virtualisation.memorySize = 3072;
        environment.systemPackages = [
          pkgs.curl
          pkgs.nftables
          pkgs.socat
          pkgs.sqlite
          pkgs.util-linux
          pkgs.yq-go
        ];

        systemd.services.cliproxy-api.serviceConfig.KillSignal = lib.mkForce "SIGKILL";
        modules.services.cliproxy-api = {
          enable = true;
          authKeyFile = "${cliproxyDir}/authkey";
          credentials = builtins.mapAttrs (_: name: "${cliproxyDir}/${name}") cliproxyRefs;
          settings = {
            management.secret-key = "op://mootward/cliproxyapi/management-secret-unhashed";
            access.api-keys = [
              "op://mootward/cliproxyapi/credential"
              "op://mootward/cliproxyapi/empty-field"
              "op://mootward/cliproxyapi/nbsp-field"
              "op://mootward/cliproxyapi/sep-field"
            ];
            api-keys.openai-compatibility = [
              {
                name = "openrouter";
                base-url = "https://openrouter.ai/api/v1";
                keys = [ { api-key = "op://mootward/OpenRouter/credential"; } ];
                models = [ { name = "test/upstream-model"; } ];
              }
            ];
          };
        };

        modules.services.ts-broker = {
          enable = true;
          authKeyFile = "/run/ts-broker-test/authkey";
          members = {
            "admin@example" = "casey";
            "member@example" = "viki";
          };
          admins = [ "casey" ];
          onepassword = {
            url = brokerConnectUrl;
            tokenFile = "/run/ts-broker-test/token";
          };
        };

        modules.services.databasus = {
          enable = true;
          domain = "databasus.example.test";
        };
        modules.zfs.datasets.enable = lib.mkForce false;
        virtualisation.oci-containers.containers.databasus.autoStart = lib.mkForce false;
        users.users.postgres.uid = lib.mkForce 999;
        users.groups.postgres.gid = lib.mkForce 999;
        services.postgresql = {
          enable = true;
          package = pkgs.postgresql_17;
          dataDir = "/var/lib/databasus/pgdata";
          settings.port = 5437;
          ensureDatabases = [ "databasus" ];
        };

        modules.services.onepassword-systemd-credentials = {
          package = fakeOp;
          bootstrapTokenFile = "/run/onepassword-provider-test-token";
        };

        site.gatus.heartbeats.heartbeat-job = {
          service = "heartbeat-job";
          name = "Heartbeat Job";
          group = "Infrastructure & Operations";
          interval = "30h";
        };

        services.pipewire = {
          enable = true;
          audio.enable = true;
          pulse.enable = false;
          systemWide = true;
          wireplumber.enable = true;
          extraConfig.pipewire."99-test-sink"."context.objects" = [
            {
              factory = "adapter";
              args = {
                "factory.name" = "support.null-audio-sink";
                "node.name" = "test-output";
                "media.class" = "Audio/Sink";
                "audio.position" = [
                  "FL"
                  "FR"
                ];
              };
            }
          ];
        };

        services.linux-voice-assistant = {
          enable = true;
          package = stablePkgs.linux-voice-assistant-unstable;
          user = "lva";
          group = "pipewire";
          name = "output-only-test";
          outputOnly = true;
          audioOutputDevice = "pipewire";
        };

        services.dnsdist = {
          enable = true;
          extraConfig = ''
            setSecurityPollSuffix("")
            setLocal("127.0.0.1:53", {})
            addAction(QNameRule("id.example.test"), SpoofAction("192.0.2.10"))
          '';
        };

        modules.services.staticSites.sites = staticSites;
        environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
        services.openssh.authorizedKeysFiles = [ "/run/test-keys/%u" ];
        services.caddy = {
          enable = true;
          globalConfig = "auto_https off";
          extraConfig = lib.concatStringsSep "\n" (
            lib.mapAttrsToList (domain: handler: ''
              http://${domain} {
                ${handler}
              }
            '') config.modules.services.staticSites.handlersByDomain
          );
        };

        systemd.tmpfiles.rules = [
          "d ${cliproxyDir} 0700 root root -"
          "f+ ${cliproxyDir}/authkey 0600 root root - tskey-auth-test"
          "f+ ${cliproxyDir}/client-key 0600 root root - ${clientKey}"
          "f+ ${cliproxyDir}/management 0600 root root - management-fixture"
          "f+ ${cliproxyDir}/empty 0600 root root -"
          "f+ ${cliproxyDir}/nbsp 0600 root root - ${nbsp}"
          "f+ ${cliproxyDir}/sep 0600 root root - ${separators}"
          "f+ ${cliproxyDir}/openrouter 0600 root root - ${upstreamKey}"
          "d /run/ts-broker-test 0700 root root -"
          "f+ /run/ts-broker-test/token 0600 root root - ${brokerConnectToken}"
          "f+ /run/ts-broker-test/authkey 0600 root root - tskey-auth-test"
          "d /var/lib/databasus/pgdata 0700 999 999 -"
        ];

        users.users = {
          egress = {
            isSystemUser = true;
            group = "egress";
            extraGroups = [ "ts-broker-clients" ];
          };
          outsider = {
            isSystemUser = true;
            group = "outsider";
          };
          lva = {
            isSystemUser = true;
            group = "pipewire";
          };
        };
        users.groups = {
          egress = { };
          outsider = { };
        };

        systemd.services = {
          fake-connect = {
            requires = [ "ts-broker.service" ];
            after = [ "ts-broker.service" ];
            serviceConfig = {
              ExecStart = "${fakeBrokerConnect} /run/ts-broker/ui/proxy.sock";
              RuntimeDirectory = "fake-connect";
            };
          };
          rsyncnet-zrepl-reconcile = {
            environment = {
              EXPECTED_BUNDLE_ID = expectedBundle;
              EXPECTED_DATASETS_FILE = expectedDatasets;
              RECEIVER_ALIAS = "rsyncnet";
              RECEIVER_HOST = "receiver.example.invalid";
              SSH_DEADLINE_SECONDS = "30";
            };
            serviceConfig = {
              Type = "oneshot";
              DynamicUser = true;
              User = "rsyncnet-zrepl";
              ExecStart = lib.getExe reconciler;
              StateDirectory = "rsyncnet-zrepl-reconcile";
              StateDirectoryMode = "0700";
              RuntimeDirectory = "rsyncnet-zrepl-reconcile";
              RuntimeDirectoryMode = "0700";
              RestrictAddressFamilies = [
                "AF_UNIX"
                "AF_INET"
                "AF_INET6"
              ];
              LoadCredential = [
                "identity:${zreplIdentity}"
                "known-hosts:${zreplKnownHosts}"
              ];
            };
          };
          prepare-provider-token = {
            serviceConfig.Type = "oneshot";
            script = ''
              umask 077
              printf %s runtime-bootstrap-token > /run/onepassword-provider-test-token
            '';
          };
          fake-gatus = {
            wantedBy = [ "multi-user.target" ];
            serviceConfig.Restart = "on-failure";
            script = ''
              mkdir -p /run/gatus-heartbeat-test
              ${pkgs.openssl}/bin/openssl req -x509 -newkey rsa:2048 -nodes \
                -keyout /run/gatus-heartbeat-test/key.pem \
                -out /run/gatus-heartbeat-test/cert.pem \
                -days 1 \
                -subj /CN=status.example.test \
                -addext subjectAltName=DNS:status.example.test 2>/dev/null
              ${pkgs.python3}/bin/python - <<'PY'
              import ssl
              from http.server import BaseHTTPRequestHandler, HTTPServer
              from pathlib import Path
              from urllib.parse import parse_qs, urlparse

              class Handler(BaseHTTPRequestHandler):
                  def do_POST(self):
                      parsed = urlparse(self.path)
                      valid = (
                          parsed.path == "/api/v1/endpoints/infrastructure---operations_heartbeat-job-(dewey)/external"
                          and parse_qs(parsed.query) == {"success": ["true"]}
                          and self.headers.get("Authorization") == "Bearer heartbeat-test-token"
                      )
                      if valid:
                          Path("/run/gatus-heartbeat-vm-reported").touch()
                      self.send_response(200 if valid else 403)
                      self.send_header("Content-Length", "0")
                      self.end_headers()
                  def log_message(self, *_args):
                      pass

              server = HTTPServer(("0.0.0.0", 443), Handler)
              context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
              context.load_cert_chain("/run/gatus-heartbeat-test/cert.pem", "/run/gatus-heartbeat-test/key.pem")
              server.socket = context.wrap_socket(server.socket, server_side=True)
              server.serve_forever()
              PY
            '';
          };
          heartbeat-job = {
            environment.CURL_CA_BUNDLE = "/run/gatus-heartbeat-test/cert.pem";
            serviceConfig = {
              Type = "oneshot";
              DynamicUser = true;
              StateDirectory = "heartbeat-test";
            };
            script = ''
              touch "$STATE_DIRECTORY/completed"
            '';
          };
          idp-client = {
            wantedBy = [ "multi-user.target" ];
            reloadIfChanged = true;
            environment.GENERATION = "base";
            serviceConfig = {
              ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
              ExecReload = "${getent} ahostsv4 id.example.test";
            };
          };
        };

        specialisation.updated.configuration = {
          environment.etc."databasus-test-generation".text = "updated";
          services.dnsdist.extraConfig = lib.mkAfter "-- changed";
          systemd.services.idp-client.environment.GENERATION = lib.mkForce "changed";
        };
      };
    };

  testScript =
    { nodes, ... }:
    ''
      import json
      import re
      import shlex
      from datetime import timedelta
      from uuid import UUID

      start_all()
      machine.wait_for_unit("multi-user.target")

      def test_cliproxy_api():
          API = "http://127.0.0.1:8317"
          CONFIG = "/run/cliproxyapi/config.yaml"
          SOCKET = "/run/cliproxyapi/tailnet.sock"
          NODE = "-H 'Tailscale-Node-Name: workstead.example.ts.net.'"

          def status(path, key=None):
              auth = f"-H 'Authorization: Bearer {key}'" if key else ""
              return machine.succeed(f"curl -s -o /dev/null -w '%{{http_code}}' {auth} {API}{path}").strip()

          machine.wait_for_unit("cliproxy-api.service")
          machine.wait_for_open_port(8317, "127.0.0.1", timeout=30)

          with subtest("cliproxy: the blank fixtures hold Unicode whitespace"):
              assert machine.succeed("od -An -tx1 ${cliproxyDir}/nbsp").split() == ["c2", "a0"]
              assert machine.succeed("od -An -tx1 ${cliproxyDir}/sep").split() == ["e2", "80", "a8", "e2", "80", "a9"]
              assert machine.succeed("stat -c %s ${cliproxyDir}/empty").strip() == "0"

          with subtest("cliproxy: op:// references render from the loaded credentials"):
              rendered = json.loads(machine.succeed(f"yq -o=json '.' {CONFIG}"))
              assert rendered["access"]["api-keys"] == ["${clientKey}"], rendered["access"]
              assert rendered["management"]["secret-key"].startswith("$2"), rendered["management"]
              compat = rendered["api-keys"]["openai-compatibility"][0]
              assert compat["keys"] == [{"api-key": "${upstreamKey}"}], compat
              assert UUID(rendered["server"].pop("server-id")).version == 4
              assert rendered["server"] == {
                  "host": "127.0.0.1",
                  "port": 8317,
                  "tailnet-socket": SOCKET,
              }, rendered["server"]
              for field in ["empty-field", "nbsp-field", "sep-field"]:
                  machine.succeed(f"journalctl -u cliproxy-api | grep -q 'Skipping credential: Empty credential: op://mootward/cliproxyapi/{field}'")

          with subtest("cliproxy: serves on loopback and requires a client key"):
              assert status("/v1/models", "${clientKey}") == "200"
              assert status("/v1/models") == "401"
              assert status("/v1/models", "wrong-key") == "401"
              assert status("/v1/models", "nil") == "401"
              models = machine.succeed(f"curl -sf -H 'Authorization: Bearer ${clientKey}' {API}/v1/models")
              assert "test/upstream-model" in models, models
              machine.fail("ss -Hltn 'sport = :8317' | grep -v 127.0.0.1")

          with subtest("cliproxy: tailnet callers need no key on the socket, and TCP ignores their headers"):
              assert machine.succeed(f"stat -c '%F %a %U' {SOCKET}").strip() == "socket 600 cliproxyapi"
              sock = f"curl -s -o /dev/null -w '%{{http_code}}' --unix-socket {SOCKET}"
              assert machine.succeed(f"{sock} {NODE} http://moot-llm/v1/models").strip() == "200"
              assert machine.succeed(f"{sock} http://moot-llm/v1/models").strip() == "401"
              tcp = machine.succeed(f"curl -s -o /dev/null -w '%{{http_code}}' {NODE} {API}/v1/models").strip()
              assert tcp == "401", tcp
              machine.fail(f"runuser -u outsider -- curl -sf --unix-socket {SOCKET} {NODE} http://moot-llm/v1/models")

          with subtest("cliproxy: both processes run hardened as cliproxyapi"):
              machine.succeed("pgrep -u cliproxyapi -x ts-plug")
              machine.succeed("pgrep -u cliproxyapi -x cli-proxy-api")
              machine.succeed("systemctl show -p NoNewPrivileges --value cliproxy-api | grep -qx yes")
              machine.succeed("systemctl show -p ProtectSystem --value cliproxy-api | grep -qx strict")

          with subtest("cliproxy: OAuth auths and state persist in the state directory"):
              machine.succeed("test -d /var/lib/cliproxyapi/auths")
              machine.succeed("test -e /var/lib/cliproxyapi/kv.db")
              machine.succeed("test -d /var/lib/cliproxyapi-tailscale")
              assert machine.succeed("stat -c '%a %U' /var/lib/cliproxyapi").strip() == "700 cliproxyapi"
              machine.succeed("touch /var/lib/cliproxyapi/auths/marker.json && chown cliproxyapi /var/lib/cliproxyapi/auths/marker.json")
              machine.succeed("systemctl restart cliproxy-api.service")
              machine.wait_for_open_port(8317, "127.0.0.1", timeout=30)
              machine.succeed("test -e /var/lib/cliproxyapi/auths/marker.json")

          with subtest("cliproxy: no other user reaches the config or the credentials"):
              assert machine.succeed(f"stat -c '%a %U' {CONFIG}").strip() == "600 cliproxyapi"
              assert machine.succeed("stat -c '%a %U' /run/cliproxyapi").strip() == "700 cliproxyapi"
              machine.fail(f"runuser -u outsider -- cat {CONFIG}")
              credentials = machine.succeed("ls /run/credentials/cliproxy-api.service").split()
              assert len(credentials) == 7, credentials
              for credential in credentials:
                  machine.fail(f"runuser -u outsider -- cat /run/credentials/cliproxy-api.service/{credential}")
              pid = machine.succeed("pgrep -u cliproxyapi -x cli-proxy-api").strip()
              machine.fail(f"grep -qa '${clientKey}\\|${upstreamKey}\\|management-fixture\\|tskey-auth-test' /proc/{pid}/environ")

          with subtest("cliproxy: fails closed when only blank client keys remain"):
              machine.succeed("printf ' \\t\\n' > ${cliproxyDir}/client-key")
              machine.fail("systemctl restart cliproxy-api.service")
              machine.wait_until_succeeds("journalctl -u cliproxy-api | grep -q 'Config generation failed: No client API key resolved'")
              machine.fail("systemctl is-active cliproxy-api.service")
              machine.fail("pgrep -u cliproxyapi -x ts-plug")
              machine.fail(f"curl -s {API}/v1/models")
              machine.fail(f"test -e {CONFIG}")

      def test_ts_broker():
          SOCKET = "/run/ts-broker/decide.sock"
          UI_DIR = "/run/ts-broker/ui"
          UI_SOCKET = f"{UI_DIR}/ui.sock"
          UI = "http://ts-broker.example.ts.net"
          ADMIN = "Tailscale-User-Login: admin@example"
          DATASTAR = ["Datastar-Request: true", "Sec-Fetch-Site: same-origin"]
          credential = "BRK_UNKNOWN0"

          def decide(user="egress", **override):
              req = {"op": "decide", "identity": "tag:t3-alice", "node": "t3-alice",
                     "groups": ["agents"], "modes": ["inject"], "credential": credential,
                     "host": "api.github.com", "header": "Authorization", "mode": "inject"}
              req.update(override)
              line = shlex.quote(json.dumps(req))
              out = machine.succeed(f"printf '%s\\n' {line} | runuser -u {user} -- socat -t 5 - UNIX-CONNECT:{SOCKET}")
              return json.loads(out)

          def ui(user="ts-broker"):
              return f"runuser -u {user} -- curl -s --unix-socket {UI_SOCKET}"

          def curl(path, headers, extra=()):
              args = [ui(), "-o", "/dev/null", "-w", "'%{http_code}'", *extra]
              for h in headers:
                  args += ["-H", shlex.quote(h)]
              return machine.succeed(" ".join(args + [shlex.quote(UI + path)])).strip()

          def post(path, form=None, headers=(ADMIN, *DATASTAR)):
              extra = ["-X", "POST"]
              for k, v in (form or {}).items():
                  extra += ["--data-urlencode", shlex.quote(f"{k}={v}")]
              return curl(path, headers, extra)

          def act(path, payload, headers=(ADMIN, *DATASTAR)):
              body = shlex.quote(json.dumps(payload))
              return curl(path, [*headers, "Content-Type: application/json"], ["-X", "POST", "--data", body])

          def flash(path, payload):
              body = shlex.quote(json.dumps(payload))
              headers = " ".join("-H " + shlex.quote(h) for h in (ADMIN, *DATASTAR, "Content-Type: application/json"))
              return machine.succeed(f"{ui()} -X POST {headers} --data {body} {shlex.quote(UI + path)}")

          def sql(query):
              return machine.succeed(f"sqlite3 -json /var/lib/ts-broker/broker.db {shlex.quote(query)}")

          machine.wait_for_unit("ts-broker.service")
          machine.wait_until_succeeds(f"test -S {SOCKET} && test -S {UI_SOCKET}", timeout=timedelta(seconds=60))
          machine.succeed("systemctl start fake-connect.service")
          machine.wait_until_succeeds(f"test -S {UI_DIR}/proxy.sock")

          with subtest("ts-broker: only the socket group can ask for decisions"):
              assert machine.succeed(f"stat -c '%a %G' {SOCKET}").strip() == "660 ts-broker-clients"
              machine.fail(f"echo '{{}}' | runuser -u outsider -- socat -t 2 - UNIX-CONNECT:{SOCKET}")
              assert decide() == {"decision": "deny", "reason": "unknown"}

          with subtest("ts-broker: the UI is a socket that only ts-plug's user can reach"):
              assert machine.succeed(f"stat -c '%a %U' {UI_DIR} {UI_SOCKET}").split("\n")[:2] == ["700 ts-broker", "600 ts-broker"]
              for user in ["outsider", "egress"]:
                  out = machine.fail(f"runuser -u {user} -- ls {UI_DIR} 2>&1")
                  assert "Permission denied" in out, (user, out)
                  status, out = machine.execute(f"{ui(user)} -o /dev/null -w '%{{http_code}}' -H {shlex.quote(ADMIN)} {UI}/")
                  assert status == 7 and out == "000", (user, status, out)
              assert curl("/", [ADMIN]) == "200"

          with subtest("ts-broker: the UI needs a person's Tailscale login"):
              assert curl("/", []) == "403"
              assert curl("/", ["Tailscale-User-Login;", "Tailscale-Node-Tags: tag:t3-alice"]) == "403"
              assert act("/admin/action/approval", {"id": 1, "event": "approve", "grant": "once"}, DATASTAR) == "403"

          with subtest("ts-broker: members reach their accounts and only admins reach administration"):
              MEMBER = "Tailscale-User-Login: member@example"
              assert curl("/", ["Tailscale-User-Login: stranger@example"]) == "403"
              assert [curl(p, [MEMBER]) for p in ["/", "/accounts", "/accounts/google"]] == ["200"] * 3
              assert curl("/admin", [MEMBER]) == "403"
              assert post("/admin", headers=(MEMBER, *DATASTAR)) == "403"
              assert act("/admin/action/approval", {"id": 1, "event": "approve", "grant": "once"}, [MEMBER, *DATASTAR]) == "403"
              assert curl("/admin", [ADMIN]) == "200"
              assert [curl(p, [ADMIN]) for p in ["/credentials", "/action/approval", "/status"]] == ["404"] * 3

          with subtest("ts-broker: opens no TCP port, has no firewall table and holds no capability"):
              cgroup = machine.succeed("systemctl show -p ControlGroup --value ts-broker.service").strip()
              pids = machine.succeed(f"cat /sys/fs/cgroup{cgroup}/cgroup.procs").split()
              assert len(pids) >= 2, pids
              listeners = machine.succeed("ss -Hltnp")
              assert not any(f"pid={pid}," in listeners for pid in pids), listeners
              assert "ts-broker" not in machine.succeed("nft list tables")
              for pid in pids:
                  caps = dict(line.split(":\t") for line in machine.succeed(f"grep ^Cap /proc/{pid}/status").splitlines())
                  assert {k: caps[k] for k in ["CapAmb", "CapBnd", "CapEff"]} == {
                      "CapAmb": "0000000000000000", "CapBnd": "0000000000000000", "CapEff": "0000000000000000"}, (pid, caps)

          with subtest("ts-broker: responses forbid framing and posts must be same-origin Datastar requests"):
              page_headers = machine.succeed(f"{ui()} -D - -o /dev/null -H {shlex.quote(ADMIN)} {UI}/").lower()
              assert "content-security-policy: frame-ancestors 'none'" in page_headers, page_headers
              assert "x-frame-options: deny" in page_headers, page_headers
              refused = machine.succeed(f"{ui()} -D - -o /dev/null {UI}/").lower()
              assert "x-frame-options: deny" in refused, refused
              delete = {"name": credential}
              assert act("/admin/action/delete-credential", delete, [ADMIN, "Datastar-Request: true"]) == "403"
              assert act("/admin/action/delete-credential", delete, [ADMIN, "Datastar-Request: true", "Sec-Fetch-Site: cross-site"]) == "403"
              assert act("/admin/action/delete-credential", delete, [ADMIN, "Sec-Fetch-Site: same-origin"]) == "403"

          with subtest("ts-broker: a credential is created from the catalog and assigned"):
              assert post("/admin/action/create-credential", {
                  "vault": "vlt0000000000000000000000a", "item": "itm0000000000000000000000a",
                  "field": "fld0000000000000000000000a",
                  "header": "Authorization", "hosts": "api.github.com"}) == "200"
              cred = json.loads(sql("select name, field, vault_title, item_title, field_label, editor from credential"))
              credential = cred[0]["name"]
              assert re.fullmatch("BRK_[A-Z2-7]{8}", credential), cred
              assert post("/admin/action/assign", {"credential": credential, "subjects": "group:agents",
                                             "mode": "inject", "approval": "auto"}) == "200"
              assert cred == [{"name": credential, "field": "fld0000000000000000000000a", "vault_title": "Agents",
                               "item_title": "GitHub token", "field_label": "credential",
                               "editor": "admin@example"}], cred
              requests = machine.succeed("cat /run/fake-connect/requests").split()
              assert "${brokerConnectUrl}/v1/vaults/vlt0000000000000000000000a/items/itm0000000000000000000000a" in requests, requests

          allow = {"decision": "allow", "approval": None,
                   "secret": {"vault": "vlt0000000000000000000000a", "item": "itm0000000000000000000000a",
                              "field": "fld0000000000000000000000a"},
                   "inject": {"header": "Authorization"}}

          with subtest("ts-broker: auto allows, and the ceiling, host and assignment deny"):
              assert decide() == allow
              assert decide(modes=[]) == {"decision": "deny", "reason": "mode"}
              assert decide(host="evil.example.com") == {"decision": "deny", "reason": "host"}
              assert decide(identity="tag:t3-bob", groups=[]) == {"decision": "deny", "reason": "unassigned"}

          with subtest("ts-broker: ask waits for an approval from the UI"):
              assert post("/admin/action/assign", {"credential": credential, "subjects": "group:agents",
                                             "mode": "inject", "approval": "ask"}) == "200"
              assert decide() == {"decision": "pending", "approval": "1"}
              assert decide() == {"decision": "pending", "approval": "1"}
              assert "No such approval or event." in flash("/admin/action/approval?id=1&event=approve&grant=forever", {})
              assert decide() == {"decision": "pending", "approval": "1"}
              assert act("/admin/action/approval", {"id": 1, "event": "approve", "grant": "forever"}) == "200"
              assert decide() == dict(allow, approval="1")

          with subtest("ts-broker: revoke, deny, and block"):
              assert act("/admin/action/approval", {"id": 1, "event": "revoke"}) == "200"
              assert decide() == {"decision": "pending", "approval": "2"}
              assert act("/admin/action/approval", {"id": 2, "event": "deny"}) == "200"
              assert decide() == {"decision": "pending", "approval": "3"}
              assert act("/admin/action/approval", {"id": 3, "event": "block"}) == "200"
              assert decide() == {"decision": "deny", "reason": "blocked"}

          with subtest("ts-broker: the audit log records requests, decisions, uses and changes"):
              rows = json.loads(sql("select kind, identity, actor, credential, detail from audit order by id"))
              kinds = {r["kind"] for r in rows}
              assert kinds == {"credential", "assignment", "request", "decision", "use", "approval"}, kinds
              approvals = [(json.loads(r["detail"])["state"], r["actor"]) for r in rows if r["kind"] == "approval"]
              assert approvals == [("pending", None), ("approved", "admin@example"), ("revoked", "admin@example"),
                                   ("pending", None), ("denied", "admin@example"), ("pending", None),
                                   ("blocked", "admin@example")], approvals
              uses = [r for r in rows if r["kind"] == "use"]
              assert [u["identity"] for u in uses] == ["tag:t3-alice", "tag:t3-alice"], uses
              journal = machine.succeed("journalctl -u ts-broker -o cat")
              assert "ghp_fake_secret" not in journal
              audit = [json.loads(line) for line in journal.splitlines() if line.startswith("{")]
              assert "use" in {row["kind"] for row in audit}
              machine.fail("grep -r ghp_fake_secret /var/lib/ts-broker")

      def test_mali_zrepl_reconcile():
          with subtest("mali-zrepl-reconcile: runs under DynamicUser and writes state"):
              machine.succeed("systemctl start rsyncnet-zrepl-reconcile.service")
              machine.succeed("systemctl show rsyncnet-zrepl-reconcile.service -p Result --value | grep -Fx success")
              machine.succeed("grep -F 'state=HEALTHY changed=0' /var/lib/private/rsyncnet-zrepl-reconcile/last-result")
              machine.succeed("test $(cat /var/lib/private/rsyncnet-zrepl-reconcile/failures) = 0")
              machine.succeed("test $(stat -c %a /var/lib/private/rsyncnet-zrepl-reconcile/last-result) = 600")

      def test_gatus_heartbeats():
          with subtest("gatus-heartbeats: reports heartbeat via 1Password systemd credential"):
              machine.succeed("systemctl start prepare-provider-token.service")
              machine.wait_for_unit("onepassword-credential-provider.socket")
              machine.wait_for_open_port(443)
              machine.succeed("systemctl start heartbeat-job.service")
              machine.succeed("test -e /var/lib/heartbeat-test/completed")
              machine.succeed("test -e /run/gatus-heartbeat-vm-reported")
              journal = machine.succeed("journalctl --no-pager -u heartbeat-job.service")
              assert "token is unavailable" not in journal
              assert "failed to report result" not in journal
              assert "heartbeat-test-token" not in journal

      def test_linux_voice_assistant():
          with subtest("linux-voice-assistant: runs output-only on PipeWire without Pulse"):
              machine.wait_for_unit("linux-voice-assistant.service")
              machine.wait_until_succeeds("systemctl is-active --quiet linux-voice-assistant.service")
              machine.wait_for_open_port(6053, timeout=120)
              machine.wait_for_open_port(6055, timeout=120)
              machine.wait_until_succeeds("journalctl -u linux-voice-assistant.service | grep -F 'Server started'", timeout=15)
              machine.wait_until_succeeds("journalctl -u linux-voice-assistant.service | grep -F 'Peripheral API listening'", timeout=15)
              machine.succeed("systemctl show linux-voice-assistant.service -p NRestarts --value | grep -x 0")
              machine.fail("systemctl is-active --quiet pipewire-pulse.service")
              machine.fail("test -S /run/pulse/native")
              machine.fail("journalctl -u linux-voice-assistant.service | grep -F 'no soundcard'")

      def test_databasus_and_dnsdist_switch():
          machine.wait_for_unit("postgresql.target")
          machine.wait_for_unit("dnsdist.service")
          machine.wait_for_unit("idp-client.service")
          sql = "sudo -u postgres psql -p 5437 -d databasus -v ON_ERROR_STOP=1 -c "
          machine.succeed(sql + '"CREATE TABLE probe (value integer); INSERT INTO probe VALUES (1); CHECKPOINT;"')
          invocation = machine.succeed("systemctl show postgresql -p InvocationID --value").strip()

          def check_access():
              assert machine.succeed("stat -c '%u:%g:%a' /var/lib/databasus").strip() == "999:999:770"
              machine.succeed("setpriv --reuid=999 --regid=999 --clear-groups test -w /var/lib/databasus")
              machine.succeed("sudo -u postgres test -r /var/lib/databasus/pgdata/global/pg_control")
              machine.fail("setpriv --reuid=65534 --regid=65534 --clear-groups test -x /var/lib/databasus")
              machine.succeed(sql + '"INSERT INTO probe VALUES (2); CHECKPOINT; SELECT * FROM probe;"')
              assert machine.succeed("systemctl show postgresql -p InvocationID --value").strip() == invocation

          with subtest("databasus: fresh installation grants the fixed runtime identity access, not other users"):
              check_access()

          with subtest("databasus: activation repairs legacy ownership without restarting PostgreSQL"):
              machine.succeed("chown 0:0 /var/lib/databasus")
              machine.fail("sudo -u postgres test -r /var/lib/databasus/pgdata/global/pg_control")
              machine.succeed("systemctl start systemd-tmpfiles-resetup.service")
              check_access()

          with subtest("databasus: activation repairs the former application UID without changing PGDATA"):
              machine.succeed("chown 65532:999 /var/lib/databasus && chmod 0750 /var/lib/databasus")
              machine.fail("setpriv --reuid=999 --regid=999 --clear-groups test -w /var/lib/databasus")
              machine.succeed("systemctl restart systemd-tmpfiles-resetup.service")
              check_access()

          with subtest("switch preserves PostgreSQL access and reloads dnsdist + idp-client"):
              status, output = machine.execute(
                  "${nodes.machine.system.build.toplevel}/specialisation/updated/bin/switch-to-configuration test 2>&1"
              )
              assert status == 0, f"switch-to-configuration exited {status}: {output}"
              check_access()
              machine.succeed("systemctl is-active dnsdist.service idp-client.service")
              machine.succeed("getent ahostsv4 id.example.test | grep 192.0.2.10")

          with subtest("databasus: PostgreSQL readiness rejects a stopped database"):
              machine.succeed("pg_isready -h 127.0.0.1 -p 5437 -U postgres -d databasus")
              machine.succeed("systemctl stop postgresql")
              machine.fail("pg_isready -h 127.0.0.1 -p 5437 -U postgres -d databasus")

      def test_static_sites():
          machine.wait_for_unit("caddy.service")
          machine.wait_for_unit("sshd.service")
          curl = "curl -sS"

          with subtest("static-sites: restricted SSH deployments"):
              machine.succeed("mkdir -p /run/test-keys /tmp/site-upload/assets/deep; ssh-keygen -q -t ed25519 -N \"\" -f /root/deploy-key")
              machine.succeed("cp /root/deploy-key.pub /run/test-keys/preview-publish; cp /root/deploy-key.pub /run/test-keys/disabled-deploy")
              machine.succeed("printf 'preview-ok' > /tmp/site-upload/index.html; printf 'body {}' > /tmp/site-upload/style.css; printf 'note' > /tmp/site-upload/readme.txt; printf '{}' > /tmp/site-upload/assets/deep/config.json; printf '{}' > /tmp/site-upload/assets/deep/data.json; printf 'body {}' > /tmp/site-upload/assets/hashed.css")
              ssh = "ssh -o ConnectTimeout=5 -o ServerAliveInterval=5 -o ServerAliveCountMax=2 -i /root/deploy-key -o IdentitiesOnly=yes -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o BatchMode=yes"
              rsync = f"rsync --timeout=20 -a --chmod=D755,F644 -e '{ssh}'"
              machine.succeed(f"{rsync} --delete /tmp/site-upload/ preview-publish@localhost:.")
              machine.succeed(f"{rsync} /tmp/site-upload/ preview-publish@localhost:/var/lib/static-sites/preview/")
              machine.fail(f"{ssh} -n preview-publish@localhost id")
              machine.fail(f"{ssh} -n disabled-deploy@localhost id")
              machine.fail(f"{ssh} -n other-deploy@localhost id")
              machine.fail(f"{rsync} /tmp/site-upload/ preview-publish@localhost:../other/")
              machine.fail(f"{rsync} /tmp/site-upload/ preview-publish@localhost:/var/lib/static-sites/other/")
              machine.fail(f"{rsync} preview-publish@localhost:. /tmp/stolen/")
              machine.succeed("printf 'OUTSIDE_STATIC_SITE_PROBE' > /tmp/outside-static-site.txt; ln -s /tmp/outside-static-site.txt /tmp/site-upload/escape; printf 'touch /tmp/shell-escaped' > /tmp/site-upload/.bashrc")
              machine.succeed(f"{rsync} /tmp/site-upload/ preview-publish@localhost:.")
              machine.succeed(f"{rsync} /tmp/site-upload/ preview-publish@localhost:.")
              machine.fail("test -e /tmp/shell-escaped")
              machine.fail("su -s /bin/sh preview-publish -c 'touch /var/lib/static-sites/other/forbidden'")
              machine.succeed("test $(getent passwd preview-publish | cut -d: -f6) = /var/empty")
              machine.succeed("test -d /var/lib/static-sites/disabled")

          with subtest("static-sites: cache precedence, validators, and SPA fallback"):
              machine.wait_until_succeeds(f"{curl} -f http://preview.example.test/ | grep preview-ok")

              def headers(url):
                  output = machine.succeed(f"{curl} -D - -o /dev/null http://{url}")
                  return {k.lower(): v.strip() for line in output.splitlines() if ': ' in line for k, v in [line.split(': ', 1)]}

              expected = {
                  "/": "public, max-age=0, must-revalidate",
                  "/client/route": "public, max-age=0, must-revalidate",
                  "/assets/missing.css": "public, max-age=0, must-revalidate",
                  "/style.css": "public, max-age=120",
                  "/readme.txt": "public, max-age=60",
                  "/assets/hashed.css": "public, max-age=31536000, immutable",
                  "/assets/deep/data.json": "public, max-age=300",
                  "/assets/deep/config.json": "no-store",
              }
              for path, policy in expected.items():
                  actual = headers("preview.example.test" + path)
                  assert actual.get("cache-control") == policy, (path, actual)
              preview = headers("preview.example.test/")
              assert "etag" in preview and "last-modified" in preview, preview
              etag = preview["etag"]
              result = machine.succeed(f"{curl} -o /dev/null -w '%{{http_code}}' -H 'If-None-Match: {etag}' http://preview.example.test/")
              assert result == "304", result
              machine.succeed("su -s /bin/sh other-deploy -c 'echo other-ok > /var/lib/static-sites/other/index.html'")
              assert "cache-control" not in headers("other.example.test/other/")
              machine.succeed("su -s /bin/sh other-deploy -c 'echo special > /var/lib/static-sites/other/special.txt'")
              assert headers("other.example.test/other/special.txt")["cache-control"] == "no-store"
              assert "cache-control" not in headers("other.example.test/other/missing")
              assert "cache-control" not in headers("other.example.test/other")
              body = machine.succeed(f"{curl} -f http://preview.example.test/escape")
              assert body == "preview-ok", body

          with subtest("static-sites: content is stored on /persist and survives Caddy restart"):
              machine.succeed("findmnt -n -o SOURCE /var/lib/static-sites | grep -F '/persist'")
              machine.succeed("grep -qx preview-ok /persist/var/lib/static-sites/preview/index.html")
              machine.succeed("systemctl restart caddy.service")
              machine.wait_for_unit("caddy.service")
              machine.wait_until_succeeds(f"{curl} -f http://preview.example.test/ | grep preview-ok")

      test_mali_zrepl_reconcile()
      test_gatus_heartbeats()
      test_linux_voice_assistant()
      test_cliproxy_api()
      test_ts_broker()
      test_databasus_and_dnsdist_switch()
      test_static_sites()
    '';
}

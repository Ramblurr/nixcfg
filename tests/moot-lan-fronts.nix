{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  secretFile = pkgs.writeText "moot-lan-test-secrets.yaml" "{}\n";
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  ports = {
    cgit = 18085;
    neogrok = 13081;
    mcp = 13082;
    nixbot = 13500;
  };
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      inputs.impermanence.nixosModules.impermanence
      inputs.sops-nix.nixosModules.sops
      ../modules/motd.nix
      ../modules/site/gatus.nix
      ../modules/services/caddy.nix
      ../modules/services/onepassword-systemd-credentials.nix
      ../modules/services/forgejo.nix
      ../modules/services/moot-lan-fronts.nix
      ../hosts/peirce/moot-lan.nix
      {
        options = {
          repo.secrets = stub;
          site.net = stub;
          modules.zfs.datasets.properties = stub;
          modules.services.dependency-mirror = stub;
          modules.services.neogrok = stub;
          modules.services.code-search-mcp = stub;
        };
      }
      {
        nixpkgs.pkgs = pkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        repo.secrets = {
          global.email.acme = "admin@example.test";
          home-ops = {
            workDomain = "example.test";
            ports.nixbot = ports.nixbot;
          };
        };
        site.net.mgmt.hosts4.mootforge = [ "127.0.0.1" ];
        modules.services = {
          caddy.edge = {
            certificateHosts = [ "git.example.test" ];
            acmeEmail = "admin@example.test";
          };
          forgejo = {
            enable = true;
            domain = "git.example.test";
            appName = "Test";
            user.uid = 990;
            group.gid = 990;
          };
          dependency-mirror = {
            domain = "src.example.test";
            listenAddress = "127.0.0.1";
            cgitPort = ports.cgit;
          };
          neogrok = {
            listenAddress = "127.0.0.1";
            port = ports.neogrok;
          };
          code-search-mcp.port = ports.mcp;
        };
      }
    ];
  };
  cfg = evaluated.config;
  caddyConfig = cfg.services.caddy.configFile;
  fronts = cfg.modules.services.mootLanFronts;
  echo = pkgs.writeText "echo.py" ''
    import json, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Echo(BaseHTTPRequestHandler):
        def reply(self):
            body = json.dumps({"backend": sys.argv[2], "method": self.command, "path": self.path,
                               "headers": {k.lower(): v for k, v in self.headers.items()}}).encode()
            self.send_response(200)
            self.send_header("content-type", "application/json")
            self.send_header("content-length", str(len(body)))
            self.end_headers()
            if self.command != "HEAD":
                self.wfile.write(body)
        do_GET = do_HEAD = do_POST = do_DELETE = do_PUT = reply

    ThreadingHTTPServer(("127.0.0.1", int(sys.argv[1])), Echo).serve_forever()
  '';
in
assert fronts.git.upstream == "unix:/run/forgejo-http/forgejo.sock";
assert fronts.git.nodeUserTag == "tag:moot-wright";
assert cfg.systemd.services.moot-lan-git.serviceConfig.SupplementaryGroups == [ "forgejo-http" ];
assert
  cfg.services.forgejo.settings.security.REVERSE_PROXY_AUTHENTICATION_USER == "Tailscale-Node-User";
assert !cfg.services.forgejo.settings.service.ENABLE_REVERSE_PROXY_AUTO_REGISTRATION;
pkgs.runCommand "moot-lan-fronts-test"
  {
    nativeBuildInputs = [
      pkgs.caddy-with-security
      pkgs.curl
      pkgs.jq
      pkgs.python3
    ];
  }
  ''
    set -euo pipefail
    for backend in cgit:${toString ports.cgit} neogrok:${toString ports.neogrok} mcp:${toString ports.mcp} nixbot:${toString ports.nixbot}; do
      python3 ${echo} "''${backend#*:}" "''${backend%%:*}" >/dev/null 2>&1 &
    done
    {
      printf '{\n\tadmin off\n\tauto_https off\n\tstorage file_system %s\n}\n' "$TMPDIR/caddy-data"
      sed -n '/^http:\/\/:3411 {/,/^}/p; /^http:\/\/:3412 {/,/^}/p' ${caddyConfig}
    } > "$TMPDIR/fronts.Caddyfile"
    HOME="$TMPDIR" XDG_DATA_HOME="$TMPDIR" XDG_CONFIG_HOME="$TMPDIR" \
      caddy run --config "$TMPDIR/fronts.Caddyfile" --adapter caddyfile >"$TMPDIR/caddy.log" 2>&1 &

    request() {
      curl -s -o "$TMPDIR/body" -w '%{http_code}' --retry 20 --retry-connrefused --retry-delay 1 \
        -H 'Host: moot-front.example.ts.net' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' "$@"
    }
    expect() {
      local want=$1 backend=$2
      shift 2
      local got
      got=$(request "$@")
      if [ "$got" != "$want" ]; then
        echo "FAIL: $* -> $got, want $want" >&2
        cat "$TMPDIR/caddy.log" >&2
        exit 1
      fi
      if [ "$backend" != - ]; then
        jq -e --arg b "$backend" '.backend == $b and (.headers.authorization == null) and (.headers.cookie == null)' "$TMPDIR/body" >/dev/null \
          || { echo "FAIL: $* reached $(cat "$TMPDIR/body")" >&2; exit 1; }
      fi
    }
    src=http://127.0.0.1:3411
    ci=http://127.0.0.1:3412

    expect 200 cgit "$src/github.com/a/b/info/refs?service=git-upload-pack"
    jq -e '.headers.host == "src.example.test"' "$TMPDIR/body" >/dev/null
    expect 200 cgit -X POST "$src/github.com/a/b/git-upload-pack"
    expect 200 cgit "$src/github.com/a/b/tree/README.md"
    expect 200 cgit "$src/"
    expect 403 - "$src/github.com/a/b/info/refs?service=git-receive-pack"
    expect 403 - "$src/github.com/a/b/info/refs"
    expect 403 - -X POST "$src/github.com/a/b/git-receive-pack"
    expect 403 - -X POST "$src/github.com/a/b/tree/README.md"
    expect 200 neogrok "$src/search?q=x"
    expect 200 neogrok -X POST "$src/search/api/search"
    expect 200 mcp -X POST "$src/mcp/read"
    jq -e '.headers.host == "src.example.test"' "$TMPDIR/body" >/dev/null
    expect 200 mcp -X DELETE "$src/mcp/read"
    expect 403 - -X POST "$src/mcp"
    expect 403 - -X POST "$src/mcp/all"
    expect 403 - "$src/mcp/read"
    expect 403 - "$src/edit/"
    expect 403 - -X POST "$src/edit/api/repos"

    expect 200 nixbot "$ci/"
    jq -e '.headers.host == "ci.example.test"' "$TMPDIR/body" >/dev/null
    expect 200 nixbot "$ci/api/repos"
    expect 200 nixbot "$ci/repos/gitea/ol/busker/builds/1/logs/x"
    expect 403 - -X POST "$ci/api/repos/gitea/ol/busker/builds/1/restart"
    expect 403 - -X POST "$ci/builds/cancel-all"
    expect 403 - -X PUT "$ci/api/v1/current-task/state/x/data"
    expect 403 - "$ci/api/v1/current-task/state/x/data"
    expect 403 - "$ci/login/gitea"
    expect 403 - "$ci/auth/gitea/callback"
    expect 403 - "$ci/settings"
    expect 403 - "$ci/metrics"
    touch "$out"
  ''

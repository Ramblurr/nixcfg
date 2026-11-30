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
    import json, os, socketserver, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Echo(BaseHTTPRequestHandler):
        def reply(self):
            body = json.dumps({"backend": sys.argv[2], "method": self.command, "path": self.path,
                               "headers": {k.lower(): v for k, v in self.headers.items()}}).encode()
            self.send_response(200)
            self.send_header("set-cookie", "session=minted")
            self.send_header("content-type", "application/json")
            self.send_header("content-length", str(len(body)))
            self.end_headers()
            if self.command != "HEAD":
                self.wfile.write(body)
        do_GET = do_HEAD = do_POST = do_DELETE = do_PUT = reply

        def address_string(self):
            return "local"

    class UnixServer(socketserver.ThreadingMixIn, socketserver.UnixStreamServer):
        daemon_threads = True

    if sys.argv[1].startswith("/"):
        server = UnixServer(sys.argv[1], Echo)
        os.chmod(sys.argv[1], 0o666)
    else:
        server = ThreadingHTTPServer(("127.0.0.1", int(sys.argv[1])), Echo)
    server.serve_forever()
  '';
in
assert fronts.git.upstream == "unix:/run/moot-lan-git/http.sock";
assert
  fronts.git.nodeUsers == {
    tag = "tag:moot-wright";
    names = import ../config/moot-wrights.nix;
  };
assert cfg.services.forgejo.settings.repository.ENABLE_PUSH_CREATE_USER;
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
    python3 ${echo} "$TMPDIR/forgejo.sock" forgejo >/dev/null 2>&1 &
    for backend in cgit:${toString ports.cgit} neogrok:${toString ports.neogrok} mcp:${toString ports.mcp} nixbot:${toString ports.nixbot}; do
      python3 ${echo} "''${backend#*:}" "''${backend%%:*}" >/dev/null 2>&1 &
    done
    {
      printf '{\n\tadmin off\n\tauto_https off\n\tstorage file_system %s\n}\n' "$TMPDIR/caddy-data"
      sed -n '/^http:\/\/:341[012] {/,/^}/p' ${caddyConfig} \
        | sed "s|/run/moot-lan-git/|$TMPDIR/|; s|/run/forgejo-http/|$TMPDIR/|"
    } > "$TMPDIR/fronts.Caddyfile"
    HOME="$TMPDIR" XDG_DATA_HOME="$TMPDIR" XDG_CONFIG_HOME="$TMPDIR" \
      caddy run --config "$TMPDIR/fronts.Caddyfile" --adapter caddyfile >"$TMPDIR/caddy.log" 2>&1 &

    request() {
      curl -s -D "$TMPDIR/headers" -o "$TMPDIR/body" -w '%{http_code}' --retry 20 --retry-connrefused --retry-delay 1 \
        -H 'Host: moot-front.example.ts.net' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' "$@"
    }
    expect() {
      local want=$1 backend=$2
      shift 2
      local got
      got=$(request "$@") || true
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
    git() {
      local want=$1
      shift
      expect "$want" "$@" --unix-socket "$TMPDIR/http.sock" -H 'Tailscale-Node-User: workstead'
    }
    jq_body() {
      jq -e "$1" "$TMPDIR/body" >/dev/null || { echo "FAIL: $1 on $(cat "$TMPDIR/body")" >&2; exit 1; }
    }
    g=http://moot-git
    for _ in $(seq 50); do
      [ -S "$TMPDIR/http.sock" ] && [ -S "$TMPDIR/forgejo.sock" ] && break
      sleep 0.2
    done

    git 200 forgejo "$g/casey/skills.git/info/refs?service=git-upload-pack"
    jq_body '.headers.host == "git.example.test" and .headers["tailscale-node-user"] == "workstead"'
    grep -qi '^set-cookie' "$TMPDIR/headers" && { echo "FAIL: Set-Cookie reached the caller" >&2; exit 1; }
    git 200 forgejo -X POST "$g/casey/skills.git/git-upload-pack"
    git 200 forgejo -X POST "$g/casey/skills/git-upload-pack"
    git 200 forgejo "$g/workstead/new.git/info/refs?service=git-receive-pack"
    git 200 forgejo -X POST "$g/workstead/new.git/git-receive-pack"
    git 200 forgejo "$g/api/v1/repos/casey/skills"
    git 200 forgejo "$g/api/v1/users/workstead/repos"
    git 200 forgejo "$g/casey/skills/src/branch/main/README.md"
    git 403 - -X POST "$g/api/v1/users/workstead/tokens"
    git 403 - "$g/api/v1/users/workstead/tokens"
    git 403 - -X POST "$g/api/v1//users/workstead/tokens"
    git 403 - -X POST "$g/api/v1/user/keys"
    git 403 - "$g/api/v1/user"
    git 403 - "$g/api/v1/user/applications/oauth2"
    git 403 - -X POST "$g/api/v1/user/repos"
    git 403 - -X POST "$g/api/v1/repos/casey/skills/forks"
    git 403 - -X POST "$g/user/settings/applications"
    git 403 - -X POST "$g/user/settings/keys"
    git 403 - "$g/user/settings"
    git 403 - "$g//user/settings/applications"
    git 403 - "$g/login/oauth/authorize?client_id=x"
    git 403 - "$g/api/packages/casey/generic/x/1/y"
    git 403 - -X POST "$g/casey/skills/issues/new"
    git 403 - -X POST "$g/user/logout"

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
    expect 200 mcp "$src/mcp/read"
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

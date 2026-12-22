{ pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  ports = {
    cgit = 18085;
    neogrok = 13081;
    mcp = 13082;
    shim = 9080;
  };
  echo = pkgs.writeText "echo.py" ''
    import json, sys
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

    ThreadingHTTPServer(("127.0.0.1", int(sys.argv[1])), Echo).serve_forever()
  '';
in
pkgs.testers.runNixOSTest {
  name = "moot-git-fronts";
  nodes = {
    peirce =
      { config, ... }:
      {
        imports = [
          ../modules/motd.nix
          ../modules/site/gatus.nix
          ../modules/services/caddy.nix
          ../modules/services/onepassword-systemd-credentials.nix
          ../modules/services/forgejo.nix
          ../modules/services/moot-git-front.nix
          ../modules/services/moot-lan-fronts.nix
          ../hosts/peirce/moot-lan.nix
        ];
        options = {
          repo.secrets = stub;
          site.net = stub;
          environment.persistence = stub;
          modules.impermanence.enable = lib.mkEnableOption "";
          modules.zfs.datasets.properties = stub;
          modules.services.dependency-mirror = stub;
          modules.services.neogrok = stub;
          modules.services.code-search-mcp = stub;
        };
        config = {
          virtualisation = {
            cores = 2;
            memorySize = 2048;
          };
          environment.systemPackages = [
            pkgs.curl
            pkgs.git
            pkgs.jq
            pkgs.python3
            pkgs.socat
          ];
          modules.services.onepassword-systemd-credentials = {
            enable = true;
            connectHosts = [ "https://127.0.0.1:9443" ];
          };
          systemd.services = {
            caddy-env-setup = {
              serviceConfig = {
                LoadCredential = lib.mkForce [ ];
                ExecStartPre = lib.mkForce [ ];
              };
              script = lib.mkForce "echo DESEC_API_TOKEN=test > /run/caddy-env/caddy.env";
            };
          }
          // lib.genAttrs [ "moot-lan-git" "moot-lan-src" ] (_: {
            wantedBy = lib.mkForce [ ];
          });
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
          services.forgejo.settings.server.OFFLINE_MODE = lib.mkForce true;
          assertions = [
            {
              assertion =
                config.modules.services.mootLanFronts.git.nodeUsers.names == import ../config/moot-wrights.nix;
              message = "moot-git names exactly the wrights";
            }
            {
              assertion = !(config.modules.services.mootLanFronts ? ci);
              message = "moot-ci runs on mootforge, beside nixbot";
            }
          ];
        };
      };

    dewey =
      { config, ... }:
      {
        imports = [
          ../modules/motd.nix
          ../modules/site/gatus.nix
          ../modules/services/caddy.nix
          ../modules/services/onepassword-systemd-credentials.nix
          ../modules/services/forgejo.nix
          ../modules/services/moot-git-front.nix
          ../modules/services/moot-lan-fronts.nix
          ../hosts/dewey/moot-home-git.nix
        ];
        options = {
          repo.secrets = stub;
          site.net = stub;
          environment.persistence = stub;
          modules.impermanence.enable = lib.mkEnableOption "";
          modules.zfs.datasets.properties = stub;
        };
        config = {
          virtualisation = {
            cores = 2;
            memorySize = 2048;
          };
          environment.systemPackages = [
            pkgs.curl
            pkgs.git
            pkgs.jq
            pkgs.socat
          ];
          modules.services.onepassword-systemd-credentials = {
            enable = true;
            connectHosts = [ "https://127.0.0.1:9443" ];
          };
          systemd.services = {
            caddy-env-setup = {
              serviceConfig = {
                LoadCredential = lib.mkForce [ ];
                ExecStartPre = lib.mkForce [ ];
              };
              script = lib.mkForce "echo DESEC_API_TOKEN=test > /run/caddy-env/caddy.env";
            };
            moot-lan-git.wantedBy = lib.mkForce [ ];
          };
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
          };
          services.forgejo.settings.server.OFFLINE_MODE = lib.mkForce true;
          assertions =
            let
              front = config.modules.services.mootLanFronts.git;
            in
            [
              {
                assertion =
                  front.nodeUsers == {
                    tag = "tag:moot-wright";
                    names = [
                      "homestead"
                      "workstead"
                    ]
                    ++ map (member: member.name) (import ../config/moot-members.nix).homestead;
                  };
                message = "moot-home-git signs in homestead, its member wrights and workstead, and nobody else";
              }
              {
                assertion = front.tag == "tag:moot-home-git";
                message = "moot-home-git has its own tag, so the policy can keep the other steads out";
              }
            ];
        };
      };
  };

  testScript =
    { nodes, ... }:
    let
      peirceForgejo = nodes.peirce.services.forgejo;
      deweyForgejo = nodes.dewey.services.forgejo;
    in
    ''
      import json

      start_all()

      def test_peirce_lan_fronts():
          fj = "runuser -u forgejo -- env FORGEJO_WORK_DIR=${peirceForgejo.stateDir} FORGEJO_CUSTOM=${peirceForgejo.customDir} ${lib.getExe peirceForgejo.package}"
          fj_sock = "${peirceForgejo.settings.server.HTTP_ADDR}"
          git_sock = "/run/moot-lan-git/http.sock"
          as_front = "runuser -u moot-lan --"
          wright = "Tailscale-Node-User: workstead"

          def front(args, user=as_front):
              return peirce.succeed(f"{user} curl -s -o /tmp/body -w '%{{http_code}}' --unix-socket {git_sock} -H 'Host: moot-git.example.ts.net' -H '{wright}' {args}").strip()

          def expect(code, args):
              got = front(args)
              assert got == str(code), f"{args}: {got}, want {code}: {peirce.succeed('cat /tmp/body')}"

          def caddy_up():
              peirce.wait_for_unit("caddy.service")
              peirce.wait_until_succeeds(f"test -S {git_sock}")

          peirce.wait_for_unit("forgejo.service")
          peirce.wait_until_succeeds(f"test -S {fj_sock}")

          with subtest("peirce: cold start: Caddy binds the moot-git socket under its unit hardening"):
              caddy_up()
              owner = peirce.succeed("stat -c '%U:%G %a' /run/moot-lan-git").strip()
              assert owner == "caddy:moot-lan 750", owner
              peirce.succeed("systemctl stop caddy")
              peirce.succeed("rm -rf /run/moot-lan-git")
              peirce.succeed("systemctl start caddy")
              caddy_up()
              owner = peirce.succeed("stat -c '%U:%G %a' /run/moot-lan-git").strip()
              assert owner == "caddy:moot-lan 750", owner

          with subtest("peirce: only Caddy and the fronts reach the moot-git socket"):
              peirce.fail(f"runuser -u nobody -- curl -s --unix-socket {git_sock} http://x/")
              peirce.fail(f"runuser -u nobody -- curl -s --unix-socket {fj_sock} http://x/")
              peirce.fail(f"{as_front} curl -s --unix-socket {fj_sock} http://x/")

          with subtest("peirce: the admin API is a root and caddy only socket, and reload still works"):
              peirce.fail("curl -s http://127.0.0.1:2019/config/")
              peirce.succeed("curl -sf --unix-socket /run/caddy/admin.sock http://localhost/config/ > /dev/null")
              peirce.fail(f"{as_front} curl -s --unix-socket /run/caddy/admin.sock http://localhost/config/")
              peirce.fail("runuser -u nobody -- curl -s --unix-socket /run/caddy/admin.sock http://localhost/config/")
              peirce.succeed("systemctl reload caddy")
              caddy_up()
              assert peirce.succeed("systemctl is-active caddy").strip() == "active"

          with subtest("peirce: Forgejo fixtures"):
              peirce.succeed(f"{fj} admin user create --admin --username casey --email casey@example.test --password casey-password-1 --must-change-password=false")
              peirce.succeed(f"{fj} admin user create --restricted --username workstead --email workstead@example.test --random-password --must-change-password=false > /dev/null")
              token = peirce.succeed(f"{fj} admin user generate-access-token --username casey --token-name t --scopes all --raw").strip()
              api = f"curl -sf --unix-socket {fj_sock} -H 'Authorization: token {token}' -H 'Content-Type: application/json'"
              peirce.succeed(f"""{api} -d '{{"name":"pub","auto_init":true}}' http://x/api/v1/user/repos""")
              peirce.succeed(f"""{api} -d '{{"name":"priv","auto_init":true,"private":true}}' http://x/api/v1/user/repos""")
              peirce.succeed(f"""{api} -d '{{"title":"probe"}}' http://x/api/v1/repos/casey/pub/issues""")

          with subtest("peirce: git through the front: clone, push-to-create and push as the wright"):
              peirce.succeed(f"{as_front} sh -c 'socat TCP-LISTEN:${toString ports.shim},bind=127.0.0.1,fork,reuseaddr UNIX-CONNECT:{git_sock} >/dev/null 2>&1 &'")
              peirce.wait_for_open_port(${toString ports.shim})
              g = f"git -c http.extraHeader='{wright}' -c user.name='Casey Link' -c user.email=casey@example.test"
              url = "http://127.0.0.1:${toString ports.shim}"
              peirce.succeed(f"cd /tmp && {g} clone {url}/casey/pub.git pub && test -f pub/README.md")
              peirce.fail(f"cd /tmp && {g} clone {url}/casey/priv.git priv")
              peirce.succeed(f"cd /tmp && git init -q -b main made && cd made && echo hi > README.md && git add README.md && {g} commit -q -m one && {g} push {url}/workstead/made.git main")
              peirce.succeed(f"cd /tmp/made && {g} commit -q --allow-empty -m two && {g} push {url}/workstead/made main:feature")
              peirce.fail(f"cd /tmp/pub && {g} commit -q --allow-empty -m x && {g} push {url}/casey/pub.git HEAD:main")
              sha = peirce.succeed("git -C /tmp/made rev-parse main").strip()
              feeds = json.loads(peirce.succeed(f"curl -sf --unix-socket {fj_sock} -H 'Authorization: token {token}' http://x/api/v1/users/workstead/activities/feeds"))
              assert any(a["op_type"] == "create_repo" and a["act_user"]["login"] == "workstead" for a in feeds), feeds

          with subtest("peirce: the read API routes a wright needs"):
              retry(lambda _: front("'http://x/api/v1/repos/workstead/made/branches/main'") == "200")
              for path in [
                  "",
                  "/branches",
                  "/branches/main",
                  "/commits",
                  f"/commits/{sha}/statuses",
                  f"/commits/{sha}/status",
                  "/contents/README.md",
                  "/raw/README.md",
                  "/issues",
                  "/pulls",
              ]:
                  expect(200, f"'http://x/api/v1/repos/workstead/made{path}'")
              expect(404, "'http://x/api/v1/repos/casey/priv'")
              expect(404, "'http://x/api/v1/repos/casey/pub'")

          with subtest("peirce: everything else is refused"):
              for args in [
                  "'http://x/'",
                  "'http://x/casey/pub'",
                  "'http://x/user/settings/applications'",
                  "-X POST 'http://x/user/settings/applications'",
                  "-X POST -H 'Content-Type: application/json' -d '{\"name\":\"k\",\"scopes\":[\"all\"]}' 'http://x/api/v1/users/workstead/tokens'",
                  "-X POST -H 'Content-Type: application/json' -d '{\"title\":\"k\",\"key\":\"ssh-ed25519 AAAA\"}' 'http://x/api/v1/user/keys'",
                  "'http://x/api/v1/user'",
                  "'http://x/casey/pub/settings/actions/runners'",
                  "'http://x/api/v1/repos/casey/pub/actions/runners/registration-token'",
                  "'http://x/v2/token?scope=repository:casey/pub:pull'",
                  "'http://x/v2/'",
                  "'http://x/api/packages/casey/generic/x/1/y'",
                  "'http://x/api/v1/repos/casey/pub/contents/..%2F..%2Fuser'",
                  "-I 'http://x/workstead/ghost.git/info/refs?service=git-receive-pack'",
                  "'http://x/casey/pub.git/info/refs'",
                  "'http://x/workstead/ghost.git/info/refs?service=x&service=git-receive-pack'",
                  "'http://x/workstead/ghost.git/info/refs?service=git-receive-pack&service=x'",
                  "-X POST 'http://x/casey/pub.git/git-upload-pack'",
                  "-X POST -H 'Content-Type: application/x-www-form-urlencoded' -d 'token=x' 'http://x/workstead/made.git/git-receive-pack'",
              ]:
                  expect(403, args)
              expect(404, "'http://x/api/v1/repos/workstead/ghost'")

          with subtest("peirce: credentials in the request do not change who the wright is"):
              expect(404, f"'http://x/api/v1/repos/casey/priv?token={token}'")
              expect(404, f"'http://x/api/v1/repos/casey/priv?access_token={token}'")
              expect(404, f"-H 'Authorization: token {token}' 'http://x/api/v1/repos/casey/priv'")
              headers = peirce.succeed(f"{as_front} curl -s -D - -o /dev/null --unix-socket {git_sock} -H '{wright}' 'http://x/api/v1/repos/casey/pub'")
              assert "set-cookie" not in headers.lower(), headers

          with subtest("peirce: code archive front"):
              for backend, port in [("cgit", ${toString ports.cgit}), ("neogrok", ${toString ports.neogrok}), ("mcp", ${toString ports.mcp})]:
                  peirce.succeed(f"python3 ${echo} {port} {backend} >/dev/null 2>&1 &")
                  peirce.wait_for_open_port(port)

              def check(want, backend, args):
                  got = peirce.succeed(f"curl -s -o /tmp/lan-body -w '%{{http_code}}' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {args}").strip()
                  assert got == str(want), f"{args}: {got}, want {want}"
                  if backend:
                      body = json.loads(peirce.succeed("cat /tmp/lan-body"))
                      assert body["backend"] == backend, body
                      assert "authorization" not in body["headers"] and "cookie" not in body["headers"], body
                  return got

              src = "http://127.0.0.1:3411"
              check(200, "cgit", f"'{src}/github.com/a/b/info/refs?service=git-upload-pack'")
              check(200, "cgit", f"-X POST '{src}/github.com/a/b/git-upload-pack'")
              check(200, "cgit", f"'{src}/github.com/a/b/tree/README.md'")
              check(403, None, f"'{src}/github.com/a/b/info/refs?service=git-receive-pack'")
              check(403, None, f"'{src}/github.com/a/b/info/refs'")
              check(403, None, f"-X POST '{src}/github.com/a/b/git-receive-pack'")
              check(403, None, f"-X POST '{src}/github.com/a/b/tree/README.md'")
              check(200, "neogrok", f"'{src}/search?q=x'")
              check(200, "neogrok", f"-X POST '{src}/search/api/search'")
              check(200, "mcp", f"-X POST '{src}/mcp/read'")
              check(200, "mcp", f"'{src}/mcp/read'")
              check(403, None, f"-X POST '{src}/mcp'")
              check(403, None, f"-X POST '{src}/mcp/all'")
              check(403, None, f"'{src}/edit/'")

      def test_dewey_home_git():
          fj = "runuser -u forgejo -- env FORGEJO_WORK_DIR=${deweyForgejo.stateDir} FORGEJO_CUSTOM=${deweyForgejo.customDir} ${lib.getExe deweyForgejo.package}"
          fj_sock = "${deweyForgejo.settings.server.HTTP_ADDR}"
          git_sock = "/run/moot-lan-git/http.sock"
          as_front = "runuser -u moot-lan --"
          wright = "-H 'Tailscale-Node-User: homestead'"

          def front(args, who=wright):
              return dewey.succeed(f"{as_front} curl -s -o /tmp/body -w '%{{http_code}}' --unix-socket {git_sock} -H 'Host: moot-home-git.example.ts.net' {who} {args}").strip()

          def expect(code, args, who=wright):
              got = front(args, who)
              assert got == str(code), f"{args}: {got}, want {code}: {dewey.succeed('cat /tmp/body')}"

          dewey.wait_for_unit("forgejo.service")
          dewey.wait_until_succeeds(f"test -S {fj_sock}")
          dewey.wait_for_unit("caddy.service")
          dewey.wait_until_succeeds(f"test -S {git_sock}")

          with subtest("dewey: Forgejo fixtures: an org with one private repo"):
              dewey.succeed(f"{fj} admin user create --admin --username casey --email casey@example.test --password casey-password-1 --must-change-password=false")
              token = dewey.succeed(f"{fj} admin user generate-access-token --username casey --token-name t --scopes all --raw").strip()
              api = f"curl -sf --unix-socket {fj_sock} -H 'Authorization: token {token}' -H 'Content-Type: application/json'"
              dewey.succeed(f"""{api} -d '{{"username":"sc","visibility":"private"}}' http://x/api/v1/orgs""")
              dewey.succeed(f"""{api} -d '{{"name":"family","auto_init":true,"private":true}}' http://x/api/v1/orgs/sc/repos""")
              dewey.succeed(f"{fj} admin user create --restricted --username homestead --email homestead@example.test --random-password --must-change-password=false > /dev/null")

          dewey.succeed(f"{as_front} sh -c 'socat TCP-LISTEN:${toString ports.shim},bind=127.0.0.1,fork,reuseaddr UNIX-CONNECT:{git_sock} >/dev/null 2>&1 &'")
          dewey.wait_for_open_port(${toString ports.shim})
          g = "git -c http.extraHeader='Tailscale-Node-User: homestead' -c user.name='Casey Link' -c user.email=casey@example.test"
          url = "http://127.0.0.1:${toString ports.shim}"

          with subtest("dewey: no access until a team grants it"):
              expect(404, "'http://x/api/v1/repos/sc/family'")
              dewey.fail(f"cd /tmp && {g} clone {url}/sc/family.git denied")

          with subtest("dewey: an sc team grants clone and push"):
              team = json.loads(dewey.succeed(f"""{api} -d '{{"name":"wrights","permission":"write","includes_all_repositories":true,"units":["repo.code"]}}' http://x/api/v1/orgs/sc/teams"""))
              dewey.succeed(f"{api} -X PUT http://x/api/v1/teams/{team['id']}/members/homestead")
              dewey.succeed(f"cd /tmp && {g} clone {url}/sc/family.git family && test -f family/README.md")
              dewey.succeed(f"cd /tmp/family && {g} commit -q --allow-empty -m one && {g} push origin HEAD:main")
              expect(200, "'http://x/api/v1/repos/sc/family/branches/main'")

          with subtest("dewey: a caller with no account sees nothing, and Forgejo makes it no account"):
              for who in ["", "-H 'Tailscale-Node-User: stranger'"]:
                  expect(404, "'http://x/api/v1/repos/sc/family'", who=who)
              dewey.fail(f"cd /tmp && GIT_TERMINAL_PROMPT=0 git clone {url}/sc/family.git anonymous")
              users = json.loads(dewey.succeed(f"{api} http://x/api/v1/admin/users"))
              assert sorted(u["login"] for u in users) == ["casey", "homestead"], users

          with subtest("dewey: routes outside the allowlist are refused"):
              for args in [
                  "'http://x/'",
                  "'http://x/api/v1/user'",
                  "'http://x/api/v1/orgs/sc/repos'",
                  "-X POST -H 'Content-Type: application/json' -d '{\"name\":\"k\"}' 'http://x/api/v1/users/homestead/tokens'",
                  "-X POST -H 'Content-Type: application/json' -d '{\"name\":\"made\"}' 'http://x/api/v1/orgs/sc/repos'",
              ]:
                  expect(403, args)

      test_peirce_lan_fronts()
      test_dewey_home_git()
    '';
}

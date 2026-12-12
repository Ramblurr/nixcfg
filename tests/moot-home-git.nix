{ pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  shimPort = 9080;
in
pkgs.testers.runNixOSTest {
  name = "moot-home-git";
  nodes.dewey =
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
        modules.zfs.datasets.properties = stub;
      };
      config = {
        virtualisation.memorySize = 2048;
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
        assertions =
          let
            front = config.modules.services.mootLanFronts.git;
          in
          [
            {
              assertion =
                front.nodeUsers == {
                  tag = "tag:moot-homestead";
                  names = [
                    "homestead"
                  ]
                  ++ map (member: member.name) (import ../config/moot-members.nix).homestead;
                };
              message = "moot-home-git signs in homestead and its member wrights, and nobody else";
            }
            {
              assertion = front.tag == "tag:moot-home-git";
              message = "moot-home-git has its own tag, so the policy can keep the other steads out";
            }
          ];
      };
    };

  testScript =
    { nodes, ... }:
    let
      forgejo = nodes.dewey.services.forgejo;
    in
    ''
      import json

      fj = "runuser -u forgejo -- env FORGEJO_WORK_DIR=${forgejo.stateDir} FORGEJO_CUSTOM=${forgejo.customDir} ${lib.getExe forgejo.package}"
      fj_sock = "${forgejo.settings.server.HTTP_ADDR}"
      git_sock = "/run/moot-lan-git/http.sock"
      as_front = "runuser -u moot-lan --"
      wright = "-H 'Tailscale-Node-User: homestead'"

      def front(args, who=wright):
          return dewey.succeed(f"{as_front} curl -s -o /tmp/body -w '%{{http_code}}' --unix-socket {git_sock} -H 'Host: moot-home-git.example.ts.net' {who} {args}").strip()

      def expect(code, args, who=wright):
          got = front(args, who)
          assert got == str(code), f"{args}: {got}, want {code}: {dewey.succeed('cat /tmp/body')}"

      start_all()
      dewey.wait_for_unit("forgejo.service")
      dewey.wait_until_succeeds(f"test -S {fj_sock}")
      dewey.wait_for_unit("caddy.service")
      dewey.wait_until_succeeds(f"test -S {git_sock}")

      with subtest("Forgejo fixtures: an org with one private repo"):
          dewey.succeed(f"{fj} admin user create --admin --username casey --email casey@example.test --password casey-password-1 --must-change-password=false")
          token = dewey.succeed(f"{fj} admin user generate-access-token --username casey --token-name t --scopes all --raw").strip()
          api = f"curl -sf --unix-socket {fj_sock} -H 'Authorization: token {token}' -H 'Content-Type: application/json'"
          dewey.succeed(f"""{api} -d '{{"username":"sc","visibility":"private"}}' http://x/api/v1/orgs""")
          dewey.succeed(f"""{api} -d '{{"name":"family","auto_init":true,"private":true}}' http://x/api/v1/orgs/sc/repos""")
          dewey.succeed(f"{fj} admin user create --restricted --username homestead --email homestead@example.test --random-password --must-change-password=false > /dev/null")

      dewey.succeed(f"{as_front} sh -c 'socat TCP-LISTEN:${toString shimPort},bind=127.0.0.1,fork,reuseaddr UNIX-CONNECT:{git_sock} >/dev/null 2>&1 &'")
      dewey.wait_for_open_port(${toString shimPort})
      g = "git -c http.extraHeader='Tailscale-Node-User: homestead' -c user.name='Casey Link' -c user.email=casey@example.test"
      url = "http://127.0.0.1:${toString shimPort}"

      with subtest("no access until a team grants it"):
          expect(404, "'http://x/api/v1/repos/sc/family'")
          dewey.fail(f"cd /tmp && {g} clone {url}/sc/family.git denied")

      with subtest("an sc team grants clone and push"):
          team = json.loads(dewey.succeed(f"""{api} -d '{{"name":"wrights","permission":"write","includes_all_repositories":true,"units":["repo.code"]}}' http://x/api/v1/orgs/sc/teams"""))
          dewey.succeed(f"{api} -X PUT http://x/api/v1/teams/{team['id']}/members/homestead")
          dewey.succeed(f"cd /tmp && {g} clone {url}/sc/family.git family && test -f family/README.md")
          dewey.succeed(f"cd /tmp/family && {g} commit -q --allow-empty -m one && {g} push origin HEAD:main")
          expect(200, "'http://x/api/v1/repos/sc/family/branches/main'")

      with subtest("a caller with no account sees nothing, and Forgejo makes it no account"):
          for who in ["", "-H 'Tailscale-Node-User: stranger'"]:
              expect(404, "'http://x/api/v1/repos/sc/family'", who=who)
          dewey.fail(f"cd /tmp && GIT_TERMINAL_PROMPT=0 git clone {url}/sc/family.git anonymous")
          users = json.loads(dewey.succeed(f"{api} http://x/api/v1/admin/users"))
          assert sorted(u["login"] for u in users) == ["casey", "homestead"], users

      with subtest("routes outside the allowlist are refused"):
          for args in [
              "'http://x/'",
              "'http://x/api/v1/user'",
              "'http://x/api/v1/orgs/sc/repos'",
              "-X POST -H 'Content-Type: application/json' -d '{\"name\":\"k\"}' 'http://x/api/v1/users/homestead/tokens'",
              "-X POST -H 'Content-Type: application/json' -d '{\"name\":\"made\"}' 'http://x/api/v1/orgs/sc/repos'",
          ]:
              expect(403, args)
    '';
}

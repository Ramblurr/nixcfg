{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  share = "/host-secrets";
  hindsightApiKey = "/run/hindsight-test/api-key";
  place.modules.services.household-swamp.host = "ward";

  swampServer = pkgs.writeText "swamp-serve.py" ''
    import json, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    class Recorder(BaseHTTPRequestHandler):
        def do_GET(self):
            if self.path == "/ready":
                with open(sys.argv[2] + "/README.md") as readme:
                    ready = "never ready" not in readme.read()
                self.send_response(200 if ready else 503)
                self.send_header("content-length", "0")
                self.end_headers()
                return
            self.do_POST()

        def do_POST(self):
            length = int(self.headers.get("content-length", 0))
            body = self.rfile.read(length).decode() if length else ""
            with open(sys.argv[1], "a") as log:
                log.write(json.dumps({"method": self.command, "path": self.path, "body": body,
                                      "headers": {k.lower(): v for k, v in self.headers.items()}}) + "\n")
            self.send_response(200)
            self.send_header("content-length", "2")
            self.end_headers()
            self.wfile.write(b"ok")

    ThreadingHTTPServer(("127.0.0.1", 3414), Recorder).serve_forever()
  '';

  swamp = pkgs.writeShellScriptBin "swamp" ''
    [ "$1" = serve ] || exit 64
    exec ${pkgs.python3.interpreter} ${swampServer} /var/lib/household-swamp/requests.jsonl "''${*: -1}"
  '';

  record = pkgs.writeShellScript "record-credentials" ''
    set -eu
    cd "$CREDENTIALS_DIRECTORY"
    for id in *; do printf '%s=%s\n' "$id" "$(cat "$id")"; done > "$1/credentials"
    id -G > "$1/groups"
  '';

  install = pkgs.writeShellScript "household-swamp-install-stub" ''
    set -eu
    cd /var/lib/household-swamp-install
    rm -rf repo
    mkdir -p repo/.swamp/pulled-extensions/@swamp/1password
    test -f /run/household-swamp-install-input/.swamp.yaml
    echo pinned > repo/.swamp/pulled-extensions/@swamp/1password/manifest.yaml
    ${record} /var/lib/household-swamp-install
  '';
in
pkgs.testers.runNixOSTest {
  name = "ward-household-swamp";

  nodes.ward = {
    imports = [
      ../guests/ward/household-swamp.nix
      place
      {
        _module.args.inputs = lib.recursiveUpdate inputs {
          llm-agents.packages.${pkgs.stdenv.hostPlatform.system} = { inherit swamp; };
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
      modules.microvm-guest.optionalHostSecrets = {
        enable = lib.mkEnableOption "";
        mountPoint = lib.mkOption { default = share; };
      };
      environment.persistence = lib.mkOption {
        type = lib.types.attrsOf (lib.types.attrsOf (lib.types.listOf lib.types.anything));
        default = { };
      };
    };
    config = {
      virtualisation = {
        diskImage = null;
        cores = 2;
        memorySize = 2048;
        emptyDiskImages = [
          {
            size = 1024;
            driveConfig.deviceExtraOpts.serial = "varlib";
          }
        ];
        fileSystems."/var/lib" = {
          device = "/dev/disk/by-id/virtio-varlib";
          fsType = "ext4";
          autoFormat = true;
          neededForBoot = true;
        };
        sharedDirectories.host-secrets = {
          source = ''"$TMPDIR"/xchg'';
          target = share;
        };
      };
      boot.kernel.sysctl."vm.panic_on_oom" = lib.mkForce 0;
      repo.secrets.global.domain = {
        home = "example.test";
        tailnet = "example.ts.net";
      };
      repo.secrets.site.site.net.prim.dhcp.reservations = [
        {
          hostname = "brother-printer";
          ip-address = "192.0.2.51";
          hw-address = "02:00:00:00:00:01";
        }
      ];
      site.net = {
        mgmt.hosts4 = {
          onepassword-connect = [ "127.0.0.1" ];
          dewey = [ "192.0.2.14" ];
        };
        prim.hosts4 = {
          dewey = [ "192.0.2.17" ];
          debord = [ "192.0.2.21" ];
        };
        svc.hosts4.dewey = [ "192.0.2.3" ];
      };
      environment.systemPackages = [
        pkgs.curl
        pkgs.git
        pkgs.python3
        pkgs.util-linux
      ];
      programs.git = {
        enable = true;
        config.url."file:///srv/git/".insteadOf = "https://git.example.test/sc/";
      };
      systemd.services = {
        household-swamp.serviceConfig = {
          ExecStartPre = "${record} /var/lib/household-swamp";
          TimeoutStartSec = lib.mkForce "20s";
        };
        household-swamp-sync.preStart = "${record} $STATE_DIRECTORY";
        household-swamp-install.serviceConfig.ExecStart = lib.mkForce install;
        moot-lan-swamp.serviceConfig.ExecStartPre = "${record} /var/lib/moot-lan-swamp";
        egress-standin = {
          wantedBy = [ "multi-user.target" ];
          script = "exec ${pkgs.python3.interpreter} -m http.server --bind 127.0.0.1 8099 --directory /var/empty";
        };
      };
    };
  };

  nodes.debord = {
    imports = [
      ./lib/debord-household-swamp.nix
      place
    ];
    systemd.services.moot-lan-hindsight.wantedBy = lib.mkForce [ ];
    environment.systemPackages = [
      pkgs.curl
      pkgs.python3
    ];
  };

  testScript = ''
    import json

    swamp_units = ["household-swamp", "household-swamp-sync", "household-swamp-install", "household-swamp-activate@", "moot-lan-swamp", "moot-swamp-proxy"]
    tokens = {"casey": "casey.secret-1f4e", "viki": "viki.secret-9a2c"}
    secrets = "/var/lib/household-swamp-secrets"
    share = "${share}"
    shared = {
        "household-swamp-swamp-api-key": "server-key",
        "household-swamp-op-connect-token": "connect-token",
        "household-swamp-install-swamp-api-key": "install-key",
        "household-swamp-sync-forgejo-token": "forgejo-token",
        "moot-lan-swamp-ts-authkey": "tskey-test",
    }

    start_all()

    with subtest("debord after the move: no Swamp unit or user, memory and Home Assistant routes stay"):
        debord.wait_for_unit("multi-user.target")
        for unit in swamp_units:
            debord.fail(f"systemctl cat {unit}.service")
        debord.fail("getent passwd household-swamp")
        debord.fail("test -e /persist/etc/household-swamp")
        for unit in ["household-hindsight", "moot-hindsight-proxy", "moot-lan-hindsight"]:
            debord.succeed(f"systemctl cat {unit}.service")

    with subtest("debord after the move: moot-hindsight passes the moot-swamp node only the member banks' memory calls"):
        requests = "/tmp/hindsight.jsonl"
        sock = "/run/moot-hindsight-proxy/http.sock"
        debord.succeed(
            f"touch {requests} && chmod 0666 {requests}",
            "install -d -m 0700 /run/hindsight-test && printf hindsight-key > ${hindsightApiKey}",
            f"systemd-run --unit=hindsight-api python3 -c \"import json,sys,http.server as h\n"
            f"class R(h.BaseHTTPRequestHandler):\n"
            f"  def do_POST(s):\n"
            f"    n=int(s.headers.get('content-length',0)); s.rfile.read(n)\n"
            f"    open('{requests}','a').write(json.dumps({{'path':s.path,'auth':s.headers.get('authorization')}})+chr(10))\n"
            f"    s.send_response(200); s.send_header('content-length','0'); s.end_headers()\n"
            f"  do_GET=do_POST\n"
            f"h.ThreadingHTTPServer(('127.0.0.1',8888),R).serve_forever()\"",
            "systemctl start moot-hindsight-proxy",
        )
        debord.wait_for_open_port(8888, "127.0.0.1")
        debord.wait_for_file(sock)

        def call(method, path, tags="tag:moot-swamp", name="moot-swamp.example.ts.net", extra=""):
            return debord.succeed(
                f"runuser -u moot-hindsight -- curl -s -o /dev/null -w '%{{http_code}}' --unix-socket {sock} "
                f"--path-as-is -X {method} -H 'Tailscale-Node-Tags: {tags}' -H 'Tailscale-Node-Name: {name}' "
                f"-H 'Tailscale-Node-User: ' {extra} 'http://moot-hindsight.example.ts.net{path}'"
            )

        def recorded():
            return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

        allowed = [f"/v1/default/banks/mycroft-{m}/{op}" for m in ["casey", "viki"] for op in ["memories", "memories/recall", "reflect"]]
        for path in allowed:
            assert call("POST", path) == "200", path
        got = recorded()
        assert [r["path"] for r in got] == allowed, got
        assert all(r["auth"] == "Bearer hindsight-key" for r in got), got

        before = len(recorded())
        for method, path, kw in [
            ("POST", allowed[0], {"tags": "tag:moot-egress"}),
            ("POST", allowed[0], {"tags": "tag:moot-swamp,tag:moot-egress"}),
            ("POST", allowed[0], {"tags": ""}),
            ("POST", allowed[0], {"name": "moot-swamp-1.example.ts.net"}),
            ("POST", allowed[0], {"name": "ward.example.ts.net"}),
            ("POST", allowed[0], {"extra": "-H 'Origin: https://evil.example'"}),
            ("GET", "/v1/default/banks/mycroft-casey/config", {}),
            ("GET", allowed[1], {}),
            ("POST", "/v1/default/banks/main/memories/recall", {}),
            ("POST", "/v1/default/banks/mycroft-unknown/reflect", {}),
            ("POST", "/v1/default/banks/mycroft-%63asey/reflect", {}),
            ("POST", "/v1/default/banks/mycroft-casey/../mycroft-viki/reflect", {}),
            ("POST", "/v1/default/banks/mycroft-casey/consolidate", {}),
            ("DELETE", "/v1/default/banks/mycroft-casey/memories", {}),
        ]:
            assert call(method, path, **kw) == "403", (method, path, kw)
        assert len(recorded()) == before, recorded()[before:]

    ward.wait_for_unit("multi-user.target")

    with subtest("ward: a tmpfs root with /var/lib on its own disk, and no /persist"):
        ward.succeed("findmnt --kernel --types tmpfs /")
        ward.succeed("findmnt --kernel --types ext4 /var/lib")
        ward.fail("findmnt /persist")
        assert "persist" not in ward.succeed("findmnt --list --noheadings --output SOURCE,TARGET")

    with subtest("ward: before a pair is active the server waits and the proxy has no tokens"):
        ward.fail("systemctl is-active household-swamp")
        assert ward.succeed("systemctl show -P ConditionResult household-swamp").strip() == "no"
        ward.fail("systemctl is-active moot-swamp-proxy")
        assert ward.succeed(f"stat -c '%U:%G %a' {secrets}").strip() == "root:root 700"

    with subtest("ward: the Swamp units run in a capped slice, apart from everything else"):
        for unit in ["household-swamp", "household-swamp-sync", "household-swamp-install", "household-swamp-activate@x"]:
            assert ward.succeed(f"systemctl show -P Slice {unit}").strip() == "household-swamp.slice", unit
        for unit in ["moot-lan-swamp", "moot-swamp-proxy", "egress-standin"]:
            assert ward.succeed(f"systemctl show -P Slice {unit}").strip() == "system.slice", unit
        assert ward.succeed("systemctl show -P MemoryMax household-swamp.slice").strip() == str(1280 * 1024 * 1024)
        assert ward.succeed("systemctl show -P CPUQuotaPerSecUSec household-swamp.slice").strip() == "1.500000s"

    with subtest("ward: the host fills the share, which the guest cannot write"):
        for name, value in shared.items():
            ward.succeed(f"printf %s {value} > /tmp/xchg/{name}")
        ward.fail(f"touch {share}/x")
        assert sorted(ward.succeed(f"ls {share}").split()) == sorted(shared)

    def git(repo, args):
        return ward.succeed(f"git -C /srv/work/{repo} {args}")

    def commit(repo, message, files=None):
        for path, text in (files or {}).items():
            ward.succeed(f"echo '{text}' > /srv/work/{repo}/{path}")
        git(repo, "add -A")
        git(repo, f"commit -q --allow-empty -m '{message}'")
        git(repo, "push -q origin main")

    def sync():
        ward.succeed("systemctl start household-swamp-sync")
        out = ward.succeed("journalctl -u household-swamp-sync --no-pager -o cat")
        return out.rsplit("systemctl start household-swamp-activate@", 1)[1].split()[0]

    def activate(pair):
        return ward.execute(f"systemctl start household-swamp-activate@{pair}")[0] == 0

    def current():
        return ward.succeed("readlink /var/lib/household-swamp-releases/current").strip()

    def credentials(unit_state):
        return dict(line.split("=", 1) for line in ward.succeed(f"cat {unit_state}/credentials").splitlines())

    with subtest("ward: sync and activation build the first pair, and the server starts on it"):
        ward.succeed("git config --global user.name t && git config --global user.email t@t && git config --global --add safe.directory '*'")
        for repo in ["household", "swamp-extensions"]:
            ward.succeed(
                f"git init -q --bare -b main /srv/git/{repo}.git",
                f"git init -q -b main /srv/work/{repo}",
                f"git -C /srv/work/{repo} remote add origin /srv/git/{repo}.git",
            )
        ward.succeed(
            "mkdir -p /srv/work/household/extensions/models",
            "echo 'swampVersion: test' > /srv/work/household/.swamp.yaml",
            """echo '{"@swamp/1password":{}}' > /srv/work/household/extensions/models/upstream_extensions.json""",
        )
        commit("household", "first", {"README.md": "household"})
        commit("swamp-extensions", "first", {"README.md": "extensions"})
        ward.succeed("chown -R household-swamp-sync /srv/git")
        first = sync()
        assert activate(first)
        first_release = current()
        ward.wait_for_unit("household-swamp.service")
        assert ward.succeed("curl -s -o /dev/null -w '%{http_code}' http://127.0.0.1:3414/ready") == "200"

    with subtest("ward: each unit loads only its own credentials from the share"):
        assert credentials("/var/lib/household-swamp") == {
            "op-connect-token": "connect-token",
            "swamp-api-key": "server-key",
        }
        assert credentials("/var/lib/household-swamp-sync") == {"forgejo-token": "forgejo-token"}
        assert credentials("/var/lib/household-swamp-install") == {"swamp-api-key": "install-key"}
        ward.succeed("systemctl start moot-lan-swamp")
        ward.wait_for_file("/var/lib/moot-lan-swamp/credentials")
        ward.succeed("systemctl stop moot-lan-swamp")
        assert credentials("/var/lib/moot-lan-swamp") == {"ts-authkey": "tskey-test"}
        assert ward.succeed("stat -c '%U %a' /var/lib/moot-lan-swamp").strip() == "moot-swamp 700"

    with subtest("ward: only the server joins the memory group, and sees the front's peer socket as household memory"):
        gid = ward.succeed("getent group household-swamp-memory | cut -d: -f3").strip()
        assert gid in ward.succeed("cat /var/lib/household-swamp/groups").split()
        assert gid not in ward.succeed("cat /var/lib/household-swamp-sync/groups").split()
        assert gid not in ward.succeed("cat /var/lib/household-swamp-install/groups").split()
        for user in ["household-swamp", "household-swamp-sync", "moot-swamp"]:
            assert gid not in ward.succeed(f"id -G {user}").split(), user
        assert ward.succeed("stat -c '%U:%G %a' /run/moot-lan-swamp-peer").strip() == "moot-swamp:household-swamp-memory 2750"
        pid = ward.succeed("systemctl show -P MainPID household-swamp").strip()
        inside = ward.succeed(f"nsenter --target {pid} --mount stat -c '%d:%i' /run/household-hindsight").strip()
        assert inside == ward.succeed("stat -c '%d:%i' /run/moot-lan-swamp-peer").strip(), inside

    with subtest("ward: the proxy reads the member tokens from root's directory and admits only member nodes"):
        for member, token in tokens.items():
            ward.succeed(f"printf %s {token} > {secrets}/token-{member} && chmod 0600 {secrets}/token-{member}")
        ward.succeed("systemctl restart moot-swamp-proxy")
        ward.wait_for_file("/run/moot-swamp-proxy/http.sock")
        sock = "/run/moot-swamp-proxy/http.sock"

        def mcp(node_user):
            return ward.succeed(
                f"runuser -u moot-swamp -- curl -s -o /dev/null -w '%{{http_code}}' --unix-socket {sock} "
                f"-X POST -H 'Tailscale-Node-User: {node_user}' -H 'Authorization: Bearer stolen' -d '{{}}' http://moot-swamp/mcp"
            )

        assert mcp("wright-casey") == "200"
        last = json.loads(ward.succeed("tail -n 1 /var/lib/household-swamp/requests.jsonl"))
        assert last["headers"]["authorization"] == f"Bearer {tokens['casey']}", last
        for other in ["", "wright-unknown", "homestead"]:
            assert mcp(other) == "403", other
        ward.fail(f"runuser -u household-swamp -- cat {secrets}/token-casey")

    with subtest("ward: a new pair, a pair that never becomes ready, and rolling back by name"):
        commit("household", "second", {"README.md": "household two"})
        second = sync()
        assert activate(second)
        second_release = current()
        assert second_release != first_release
        commit("household", "broken", {"README.md": "never ready"})
        broken = sync()
        assert not activate(broken)
        assert current() == second_release
        assert activate(first), "the previous pair activates again by name"
        assert current() == first_release
        ward.wait_for_unit("household-swamp.service")

    with subtest("ward: a server restart comes back on the same pair"):
        ward.succeed("systemctl restart household-swamp")
        ward.wait_for_unit("household-swamp.service")
        assert current() == first_release

    with subtest("ward: without its Connect token only the server fails, and it starts on its own once the file is back"):
        ward.succeed("rm /tmp/xchg/household-swamp-op-connect-token")
        ward.fail("systemctl restart household-swamp")
        ward.succeed("systemctl start household-swamp-sync")
        ward.succeed("systemctl is-active egress-standin")
        ward.succeed("printf connect-token-v2 > /tmp/xchg/household-swamp-op-connect-token")
        ward.wait_until_succeeds("systemctl is-active household-swamp", timeout=60)
        assert credentials("/var/lib/household-swamp") == {
            "op-connect-token": "connect-token-v2",
            "swamp-api-key": "server-key",
        }

    with subtest("ward: a memory hog in Swamp's slice is killed there while the rest of ward keeps serving"):
        ward.execute("timeout 120 systemd-run --slice=household-swamp.slice --unit=swamp-hog --wait python3 -c 'b = bytearray(1700 * 1024 * 1024)'")
        assert ward.succeed("systemctl show -P Result swamp-hog").strip() == "oom-kill"
        ward.succeed("curl -sf -o /dev/null http://127.0.0.1:8099/")
        ward.succeed("systemctl is-active egress-standin")

    with subtest("ward: after a reboot the state, releases, tokens and front state are back, and the server starts on its own"):
        ward.succeed("touch /var/lib/household-swamp/repo-swamp/marker")
        ward.shutdown()
        ward.start()
        ward.wait_for_unit("household-swamp.service")
        ward.wait_for_unit("moot-swamp-proxy.service")
        assert current() == first_release
        ward.succeed("test -f /var/lib/household-swamp/repo-swamp/marker")
        ward.succeed("test -d /var/lib/household-swamp-sync/clones/household.git")
        ward.succeed("test -f /var/lib/moot-lan-swamp/credentials")
        for member, token in tokens.items():
            assert ward.succeed(f"cat {secrets}/token-{member}") == token
        assert ward.succeed(f"stat -c '%U:%G %a' {secrets}").strip() == "root:root 700"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/household-swamp-releases").strip() == "root:household-swamp 750"
        assert credentials("/var/lib/household-swamp")["swamp-api-key"] == "server-key"
  '';
}

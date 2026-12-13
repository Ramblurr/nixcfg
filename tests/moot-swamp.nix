{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  secrets = "/run/moot-swamp-test";
  members = (import ../config/moot-members.nix).homestead;
  server = pkgs.writeText "swamp-serve.py" ''
    import base64, hashlib, json, sys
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
            if self.headers.get("upgrade", "").lower() == "websocket":
                return self.echo_frames()
            self.send_response(200)
            self.send_header("set-cookie", "session=minted")
            self.send_header("content-type", "application/json")
            self.send_header("content-length", "11")
            self.end_headers()
            self.wfile.write(b'{"ok":true}')

        do_GET = do_POST = reply

    ThreadingHTTPServer(("127.0.0.1", 3414), Recorder).serve_forever()
  '';
  probe = pkgs.writeShellScript "household-swamp-probe" ''
    set -eu
    repo=$(readlink -f /var/lib/household-swamp-releases/current)/household
    touch "$repo/.swamp/probe"
    if touch "$repo/README.md" 2>/dev/null; then exit 1; fi
    test -f "$repo/../swamp-extensions/README.md"
    echo "$repo" > /var/lib/household-swamp/probe-repo
  '';
in
pkgs.testers.runNixOSTest {
  name = "moot-swamp";
  nodes.debord =
    { config, ... }:
    {
      imports = [
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/moot-lan-fronts.nix
        ../hosts/debord/household-swamp.nix
        { _module.args.inputs = inputs; }
      ];
      options = {
        repo.secrets = stub;
        site.net = stub;
        environment.persistence = stub;
      };
      config = {
        environment.systemPackages = [
          pkgs.curl
          pkgs.git
          pkgs.python3
          pkgs.websocat
        ];
        programs.git = {
          enable = true;
          config.url."file:///srv/git/".insteadOf = "https://git.example.test/sc/";
        };
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        repo.secrets.global.domain.home = "example.test";
        site.net.mgmt.hosts4.onepassword-connect = [ "127.0.0.1" ];
        systemd.services = {
          moot-lan-swamp.wantedBy = lib.mkForce [ ];
          moot-swamp-proxy = {
            wantedBy = lib.mkForce [ ];
            serviceConfig.LoadCredential = lib.mkForce (
              map (member: "token-${member.id}:${secrets}/token-${member.id}") members
            );
          };
          household-swamp.serviceConfig = {
            ExecStartPre = probe;
            Restart = lib.mkForce "no";
            LoadCredential = lib.mkForce [
              "op-connect-token:${secrets}/op-connect-token"
              "swamp-api-key:${secrets}/swamp-api-key"
            ];
          };
          household-swamp-sync.serviceConfig.LoadCredential = lib.mkForce [
            "forgejo-token:${secrets}/forgejo-token"
          ];
        };
        assertions =
          let
            consumers = config.modules.services.onepassword-systemd-credentials.consumers;
          in
          [
            {
              assertion =
                consumers.moot-lan-swamp == {
                  ts-authkey = "op://home-ops-prod/moot-swamp/auth-key";
                };
              message = "moot-swamp logs in with its own auth key";
            }
            {
              assertion =
                consumers.moot-swamp-proxy == {
                  token-casey = "op://home-ops-prod/moot-swamp/token-casey";
                  token-viki = "op://home-ops-prod/moot-swamp/token-viki";
                };
              message = "the proxy holds exactly one bearer token per member";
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
          ];
      };
    };

  testScript = ''
    import json

    tokens = {"wright-casey": "casey.secret-1f4e", "wright-viki": "viki.secret-9a2c"}
    requests = "/tmp/swamp-serve.jsonl"
    sock = "/run/moot-swamp-proxy/http.sock"
    front = "http://moot-swamp.example.ts.net"
    as_front = "runuser -u moot-lan --"
    responses = []

    def call(want, node_user, args, origin=None):
        user = f"-H 'Tailscale-Node-User: {node_user}'" if node_user is not None else ""
        extra = f"-H 'Origin: {origin}'" if origin is not None else ""
        out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/body -w '\\n%{{http_code}}' --unix-socket {sock} -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {user} {extra} {args}")
        headers, code = out.rsplit("\n", 1)
        body = debord.succeed("cat /tmp/body")
        responses.append(headers + body)
        assert code == str(want), f"{node_user} {args}: {code}, want {want}: {body}"
        assert "set-cookie" not in headers.lower(), headers
        return body

    def recorded():
        return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

    def last():
        return recorded()[-1]

    debord.wait_for_unit("multi-user.target")
    debord.succeed(f"touch {requests} && chmod 0666 {requests}")
    debord.succeed(f"python3 ${server} {requests} >/dev/null 2>&1 &")
    debord.wait_for_open_port(3414, "127.0.0.1")

    with subtest("the proxy reads each member's token from its own credentials"):
        debord.succeed("install -d -m 0700 ${secrets}")
        for user, token in tokens.items():
            debord.succeed(f"printf %s {token} > ${secrets}/token-{user.removeprefix('wright-')}")
        debord.succeed("systemctl start moot-swamp-proxy")
        debord.wait_for_file(sock)

    with subtest("each member node reaches the server with its own token, never the caller's"):
        for user, token in tokens.items():
            call(200, user, f"-X POST -d '{{}}' '{front}/api/v1/serve/request?x=1'")
            got = last()
            assert got["path"] == "/api/v1/serve/request?x=1" and got["body"] == "{}", got
            assert got["headers"]["authorization"] == f"Bearer {token}", got
            assert got["headers"]["host"] == "127.0.0.1:3414", got
            for header in ["cookie", "origin", "x-forwarded-for", "x-forwarded-proto", "x-forwarded-host"]:
                assert header not in got["headers"], got
            call(200, user, f"'{front}/health'")
            assert last()["headers"]["authorization"] == f"Bearer {token}", last()

    with subtest("a WebSocket session from a member streams with that member's token"):
        out = debord.succeed(f"echo ping | {as_front} websocat -1 --ws-c-uri={front.replace('http', 'ws')}/ -H='Tailscale-Node-User: wright-viki' -H='Authorization: Bearer stolen' - ws-c:unix:{sock}")
        assert out.strip() == "echo:ping", out
        got = last()
        assert got["path"] == "/" and got["headers"]["upgrade"].lower() == "websocket", got
        assert got["headers"]["authorization"] == f"Bearer {tokens['wright-viki']}", got

    with subtest("callers without a member node user, and routes the CLI does not use, never reach the server"):
        before = len(recorded())
        for user in [None, "", "homestead", "wright-unknown"]:
            call(403, user, f"'{front}/api/v1/health'")
        for args in [
            f"'{front}/dashboard'",
            f"'{front}/dashboard/'",
            f"-X POST '{front}/mcp'",
            f"-X POST '{front}/hooks/github'",
            f"-X POST '{front}/auth/device'",
            f"'{front}/internal/runs'",
            f"'{front}/data/x'",
            f"'{front}/.well-known/oauth-authorization-server'",
            f"--path-as-is '{front}/api/v1/../../dashboard'",
            f"--path-as-is '{front}/api/v1/%2e%2e/%2e%2e/mcp'",
        ]:
            call(403, "wright-casey", args)
        debord.fail(f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp/ - ws-c:unix:{sock}")
        assert len(recorded()) == before, recorded()[before:]

    with subtest("a request that carries an Origin is a browser's and is refused"):
        before = len(recorded())
        for origin in ["https://evil.example", "http://127.0.0.1:3414", "null"]:
            call(403, "wright-casey", f"'{front}/api/v1/health'", origin=origin)
        debord.fail(f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp/ -H='Tailscale-Node-User: wright-casey' -H='Origin: https://evil.example' - ws-c:unix:{sock}")
        assert len(recorded()) == before, recorded()[before:]

    with subtest("no local process but the fronts' ts-plug can reach the proxy, so none can forge a node user"):
        for user in ["nobody", "household-swamp", "household-swamp-sync"]:
            debord.fail(f"runuser -u {user} -- curl -s --unix-socket {sock} -H 'Tailscale-Node-User: wright-casey' {front}/api/v1/health")
        listening = debord.succeed("ss -Hltn | awk '{print $4}'").split()
        assert not any(a.endswith(":3415") for a in listening), listening

    with subtest("the tokens appear in no response, log or store path"):
        for r in responses:
            for token in tokens.values():
                assert token not in r, r
        journal = debord.succeed("journalctl -u moot-swamp-proxy --no-pager -o cat")
        leaked = debord.succeed("nix-store -qR /run/current-system | xargs grep -rlFs " + " ".join(f"-e {t}" for t in tokens.values()) + " || true")
        assert leaked == "", leaked
        for token in tokens.values():
            assert token not in journal, journal

    with subtest("the front is the moot-swamp node, reaches the proxy's socket and names only the member nodes"):
        start = debord.succeed("systemctl show -P ExecStart moot-lan-swamp").split("path=")[1].split(" ")[0]
        script = debord.succeed(f"cat {start}")
        for want in [
            "-hostname moot-swamp ",
            "-advertise-tags tag:moot-swamp ",
            f"-https-port 443:unix:{sock} ",
            "-node-user-tag tag:moot-homestead -node-users wright-casey,wright-viki",
        ]:
            assert want in script, script

    with subtest("the server runs token auth with the strict grant flags on loopback, and waits for a pair"):
        start = debord.succeed("systemctl show -P ExecStart household-swamp").split("path=")[1].split(" ")[0]
        script = debord.succeed(f"cat {start}")
        for want in [
            " serve --host 127.0.0.1 --port 3414 --auth-mode token --admins user:casey ",
            " --approve-requires-explicit-grant --tag-requires-explicit-grant --steps-require-explicit-grant --shutdown-drain-timeout 5m ",
            '--repo-dir "$repo"',
        ]:
            assert want in script, script
        for unit in ["household-swamp-sync", "household-swamp-activate"]:
            assert debord.succeed(f"systemctl show -P WantedBy {unit}").strip() == "", f"{unit} must not start by itself"
        debord.fail("systemctl list-unit-files | grep household-swamp-sync.timer")
        debord.succeed("systemctl start household-swamp")
        debord.fail("systemctl is-active household-swamp")
        debord.fail("test -e /var/lib/household-swamp/probe-repo")

    def commit(repo, message):
        debord.succeed(f"git -C /srv/work/{repo} commit -q --allow-empty -m '{message}' && git -C /srv/work/{repo} push -q origin main")
        return debord.succeed(f"git -C /srv/work/{repo} rev-parse HEAD").strip()

    with subtest("sync stages main of both repos as one pair, as its own user"):
        debord.succeed("printf %s forgejo-secret > ${secrets}/forgejo-token")
        for f in ["op-connect-token", "swamp-api-key"]:
            debord.succeed(f"printf %s x > ${secrets}/{f}")
        for repo in ["household", "swamp-extensions"]:
            debord.succeed(
                f"git init -q --bare -b main /srv/git/{repo}.git",
                f"git init -q -b main /srv/work/{repo}",
                f"git -C /srv/work/{repo} remote add origin /srv/git/{repo}.git",
                f"echo {repo} > /srv/work/{repo}/README.md",
                f"git -C /srv/work/{repo} add README.md",
                f"git -C /srv/work/{repo} -c user.name=t -c user.email=t@t commit -q -m 'first {repo}'",
                f"git -C /srv/work/{repo} push -q origin main",
            )
        debord.succeed("git config --global user.name t && git config --global user.email t@t && git config --global --add safe.directory '*'")
        debord.succeed("chown -R household-swamp-sync /srv/git")
        debord.succeed("systemctl start household-swamp-sync")
        out = debord.succeed("journalctl -u household-swamp-sync --no-pager -o cat")
        assert "household: none -> " in out and "swamp-extensions: none -> " in out, out
        assert "forgejo-secret" not in out, out
        assert debord.succeed("stat -c %U /var/lib/household-swamp-sync/staged/household/README.md").strip() == "household-swamp-sync"
        debord.fail("test -e /var/lib/household-swamp-releases/current")

    with subtest("activation moves the staged pair out of the sync user's reach and starts the server on it"):
        debord.succeed("systemctl start household-swamp-activate")
        debord.fail("test -e /var/lib/household-swamp-sync/staged")
        release = debord.succeed("readlink -f /var/lib/household-swamp-releases/current").strip()
        assert debord.succeed("cat /var/lib/household-swamp/probe-repo").strip() == f"{release}/household"
        debord.succeed("test -f /var/lib/household-swamp/repo-swamp/probe")
        debord.fail(f"test -e {release}/household/.swamp/probe")
        assert debord.succeed(f"stat -c '%U:%G %a' {release}/household/README.md").strip() == "root:household-swamp 640"
        debord.fail(f"runuser -u household-swamp-sync -- touch {release}/household/README.md")
        debord.fail(f"runuser -u household-swamp -- touch {release}/household/README.md")
        debord.fail(f"runuser -u nobody -- cat {release}/household/README.md")
        first = release

    with subtest("a later sync prints the commits it brings in and leaves the running pair alone"):
        rev = commit("household", "second household commit")
        debord.succeed("systemctl start household-swamp-sync")
        out = debord.succeed("journalctl -u household-swamp-sync --no-pager -o cat")
        assert "second household commit" in out, out
        assert debord.succeed("readlink -f /var/lib/household-swamp-releases/current").strip() == first
        debord.succeed("systemctl start household-swamp-activate")
        release = debord.succeed("readlink -f /var/lib/household-swamp-releases/current").strip()
        assert release != first and release.split("/")[-1].startswith(rev[:12]), release
        assert f"household {rev}" in debord.succeed(f"cat {release}/revisions")
        assert debord.succeed("cat /var/lib/household-swamp/probe-repo").strip() == f"{release}/household"
  '';
}

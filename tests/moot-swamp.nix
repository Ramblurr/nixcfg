{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  secrets = "/run/moot-swamp-test";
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
    exec ${pkgs.python3.interpreter} ${server} /var/lib/household-swamp/requests.jsonl "''${*: -1}"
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
  name = "moot-swamp";
  nodes.debord =
    { config, ... }:
    {
      imports = [
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/moot-lan-fronts.nix
        ../hosts/debord/household-swamp.nix
        ../hosts/debord/moot-ha.nix
        {
          _module.args.inputs = lib.recursiveUpdate inputs {
            llm-agents.packages.${pkgs.stdenv.hostPlatform.system} = { inherit swamp; };
          };
        }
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
        repo.secrets.global.domain = {
          home = "example.test";
          tailnet = "example.ts.net";
        };
        site.net.mgmt.hosts4.onepassword-connect = [ "127.0.0.1" ];
        systemd.services = {
          moot-lan-swamp.wantedBy = lib.mkForce [ ];
          moot-swamp-proxy.wantedBy = lib.mkForce [ ];
          moot-lan-ha.wantedBy = lib.mkForce [ ];
          moot-ha-proxy.wantedBy = lib.mkForce [ ];
          household-swamp-install.serviceConfig = {
            ExecStart = lib.mkForce install;
            LoadCredential = lib.mkForce [ "swamp-api-key:${secrets}/swamp-api-key" ];
          };
          household-swamp.serviceConfig = {
            ExecStartPre = probe;
            TimeoutStartSec = lib.mkForce "20s";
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
          ];
      };
    };

  testScript = ''
    import json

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
        out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/body -w '\\n%{{http_code}}' --unix-socket {sock} -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {user} {who} {extra} {args}")
        headers, code = out.rsplit("\n", 1)
        body = debord.succeed("cat /tmp/body")
        responses.append(headers + body)
        assert code == str(want), f"{node_user} {login} {args}: {code}, want {want}: {body}"
        if not keep_cookie:
            assert "set-cookie" not in headers.lower(), headers
        return headers.lower()

    def recorded():
        return [json.loads(line) for line in debord.succeed(f"cat {requests}").splitlines()]

    def last():
        return recorded()[-1]

    debord.wait_for_unit("multi-user.target")
    debord.succeed(f"touch {requests} && chmod 0666 {requests}")
    debord.succeed(f"systemd-run --unit=recorder python3 ${server} {requests}")
    debord.wait_for_open_port(3414, "127.0.0.1")

    with subtest("the proxy reads each member's token from root's files under /persist/etc/household-swamp"):
        assert debord.succeed("stat -c '%U:%G %a' /persist/etc/household-swamp").strip() == "root:root 700"
        for user, token in tokens.items():
            debord.succeed(f"printf %s {token} > /persist/etc/household-swamp/token-{user.removeprefix('wright-')}")
        debord.succeed("chmod 0600 /persist/etc/household-swamp/*")
        debord.succeed("systemctl start moot-swamp-proxy")
        debord.wait_for_file(sock)
        debord.fail("runuser -u household-swamp -- cat /persist/etc/household-swamp/token-casey")

    with subtest("each member node reaches /mcp with POST and its own token, never the caller's"):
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

    with subtest("a member's other methods on /mcp get 405, as the stateless endpoint answers, without reaching the server"):
        before = len(recorded())
        for method in ["GET", "DELETE", "PUT"]:
            headers = call(405, "wright-casey", f"-X {method} -H 'accept: text/event-stream' '{front}/mcp'")
            assert "allow: post" in headers, headers
        assert len(recorded()) == before, recorded()[before:]

    with subtest("the swamp API, WebSocket and every other route are refused, also to members"):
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
        for path in ["/", "/mcp"]:
            debord.fail(f"echo ping | {as_front} websocat -1 --ws-c-uri=ws://moot-swamp{path} -H='Tailscale-Node-User: wright-viki' - ws-c:unix:{sock}")
        assert len(recorded()) == before, recorded()[before:]

    with subtest("callers that are no member node never reach the server"):
        before = len(recorded())
        for user in [None, "", "homestead", "wright-unknown"]:
            call(403, user, f"-X POST {mcp_headers} -d '{{}}' '{front}/mcp'")
        assert len(recorded()) == before, recorded()[before:]

    with subtest("a request that carries an Origin is a browser's and is refused"):
        before = len(recorded())
        for origin in ["https://evil.example", "http://127.0.0.1:3414", "null"]:
            call(403, "wright-casey", f"-X POST {mcp_headers} -d '{{}}' '{front}/mcp'", origin=origin)
        assert len(recorded()) == before, recorded()[before:]

    with subtest("the operator login reaches the dashboard, its API and WebSocket, with its session cookie"):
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

    with subtest("any other login, or none, does not reach the dashboard"):
        before = len(recorded())
        for login in [None, "viki@passkey"]:
            call(403, None, f"'{front}/dashboard'", login=login)
        assert len(recorded()) == before, recorded()[before:]

    with subtest("moot-swamp's ts-plug has a uid and group of its own, so moot-ha's ts-plug cannot reach its proxy"):
        assert debord.succeed("systemctl show -P User moot-lan-swamp").strip() == "moot-swamp"
        assert debord.succeed("systemctl show -P Group moot-swamp-proxy").strip() == "moot-swamp"
        assert debord.succeed("systemctl show -P User moot-lan-ha").strip() == "moot-lan"
        assert debord.succeed("stat -c %G /run/moot-swamp-proxy").strip() == "moot-swamp"
        for user in ["moot-lan", "nobody", "household-swamp", "household-swamp-sync"]:
            debord.fail(f"runuser -u {user} -- curl -sf --unix-socket {sock} -X POST -H 'Tailscale-Node-User: wright-casey' {front}/mcp")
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

    with subtest("the server runs token auth and MCP with the strict grant flags on loopback, and waits for a pair"):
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

    with subtest("sync fetches main of both repos as its own user and names the pair to activate"):
        debord.succeed("systemctl stop recorder")
        debord.wait_for_closed_port(3414, "127.0.0.1")
        debord.succeed("install -d -m 0700 ${secrets}")
        debord.succeed("printf %s forgejo-secret > ${secrets}/forgejo-token")
        for f in ["op-connect-token", "swamp-api-key"]:
            debord.succeed(f"printf %s x > ${secrets}/{f}")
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

    with subtest("activation refuses a malformed pair and a commit that is not on the synced main"):
        for bad in ["latest", f"{hh[:12]}-{ext[:12]}", f"{'0' * 40}-{ext}", f"{hh}-{'f' * 40}"]:
            assert not activate(bad), bad
        debord.fail("test -e /var/lib/household-swamp-releases/current")
        assert debord.succeed("ls /var/lib/household-swamp-releases").split() in ([], [".new"])

    with subtest("activation snapshots exactly the given commits, with the pinned extensions, out of every other user's reach"):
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

    with subtest("what the sync user does to its clones after a sync cannot change what activation builds"):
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

    with subtest("activation refuses a pair that holds a symlink"):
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

    with subtest("sync and activation never overlap"):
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

    with subtest("activation refuses a symlinked installer input before anything reads it"):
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

    with subtest("activation switches back to the previous pair when the new one never becomes ready"):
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
        debord.succeed("systemctl is-active household-swamp")
        assert debord.succeed("curl -s -o /dev/null -w '%{http_code}' http://127.0.0.1:3414/ready") == "200"
        assert debord.succeed("cat /var/lib/household-swamp/probe-repo").strip() == f"{second}/household"
  '';
}

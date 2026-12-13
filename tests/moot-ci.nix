{ pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  nixbotPort = 13500;
  authKey = "/run/moot-ci-test/ts-authkey";
  nixbot = pkgs.writeText "nixbot.py" ''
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
in
pkgs.testers.runNixOSTest {
  name = "moot-ci";
  nodes.mootforge =
    { config, ... }:
    {
      imports = [
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/moot-lan-fronts.nix
        ../hosts/mootforge/moot-ci.nix
      ];
      options = {
        repo.secrets = stub;
        site.net = stub;
        environment.persistence = stub;
        services.nixbot = stub;
      };
      config = {
        environment.systemPackages = [
          pkgs.curl
          pkgs.python3
        ];
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        services.nixbot = {
          domain = "ci.example.test";
          port = nixbotPort;
        };
        systemd.services = {
          moot-ci-proxy.wantedBy = lib.mkForce [ ];
          moot-lan-ci = {
            wantedBy = lib.mkForce [ ];
            serviceConfig.LoadCredential = lib.mkForce [ "ts-authkey:${authKey}" ];
          };
        };
        assertions = [
          {
            assertion =
              config.modules.services.onepassword-systemd-credentials.consumers == {
                moot-lan-ci.ts-authkey = "op://home-ops-prod/moot-lan/auth-key";
              };
            message = "moot-ci logs in with the shared moot-lan key, and its proxy holds no credentials";
          }
          {
            assertion = config.environment.persistence."/persist".directories == [ "/var/lib/moot-lan-ci" ];
            message = "the moot-ci node's state survives a reboot";
          }
        ];
      };
    };

  testScript = ''
    import json

    requests = "/tmp/nixbot.jsonl"
    sock = "/run/moot-ci-proxy/http.sock"
    front = "http://moot-ci.example.ts.net"

    def call(want, args):
        out = mootforge.succeed(f"runuser -u moot-lan -- curl -s -D - -o /dev/null --unix-socket {sock} -w '\\n%{{http_code}}' -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {args}")
        headers, code = out.rsplit("\n", 1)
        assert code == str(want), f"{args}: {code}, want {want}"
        assert "set-cookie" not in headers.lower(), headers

    def recorded():
        return [json.loads(line) for line in mootforge.succeed(f"cat {requests}").splitlines()]

    mootforge.wait_for_unit("multi-user.target")
    mootforge.succeed(f"touch {requests}")
    mootforge.succeed(f"python3 ${nixbot} {requests} >/dev/null 2>&1 &")
    mootforge.wait_for_open_port(${toString nixbotPort}, "127.0.0.1")
    mootforge.succeed("systemctl start moot-ci-proxy")
    mootforge.wait_for_unit("moot-ci-proxy.service")
    mootforge.wait_for_file(sock)

    with subtest("GET and HEAD reach nixbot as its own domain, without the caller's credentials"):
        for method, flag, path in [("GET", "", "/"), ("GET", "", "/api/repos"), ("GET", "", "/builds/42?tab=logs"), ("HEAD", "-I", "/api/repos")]:
            call(200, f"{flag} '{front}{path}'")
            got = recorded()[-1]
            assert got["method"] == method and got["path"] == path, got
            assert got["headers"]["host"] == "ci.example.test", got
            assert "authorization" not in got["headers"] and "cookie" not in got["headers"], got

    with subtest("closed paths and every other method are refused before they reach nixbot"):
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

    with subtest("the proxy listens only on a socket the fronts' ts-plug reaches, and has no admin API"):
        pid = mootforge.succeed("systemctl show -P MainPID moot-ci-proxy").strip()
        listening = mootforge.succeed(f"ss -Hltnp | awk '/pid={pid},/ {{print $4}}'").split()
        assert listening == [], listening
        mootforge.fail(f"runuser -u nobody -- curl -s --unix-socket {sock} {front}/")
        mootforge.fail("curl -s http://127.0.0.1:2019/config/")

    with subtest("the front is the moot-ci node in front of the proxy"):
        start = mootforge.succeed("systemctl show -P ExecStart moot-lan-ci").split("path=")[1].split(" ")[0]
        script = mootforge.succeed(f"cat {start}")
        for want in [
            "-hostname moot-ci ",
            "-advertise-tags tag:moot-lan ",
            "-dir /var/lib/moot-lan-ci ",
            f"-https-port 443:unix:{sock} ",
        ]:
            assert want in script, script
        assert "-ssh-stdio" not in script and "-node-users" not in script, script

    with subtest("a node state copied from another host becomes the moot-lan user's"):
        mootforge.succeed("install -d -m 0700 /run/moot-ci-test && printf %s tskey-test > ${authKey}")
        mootforge.succeed("install -d -m 0700 /var/lib/moot-lan-ci/tsnet && printf '{}' > /var/lib/moot-lan-ci/tailscaled.state")
        mootforge.succeed("chown -R 4242:4242 /var/lib/moot-lan-ci")
        mootforge.succeed("systemctl start moot-lan-ci")
        mootforge.wait_until_succeeds("systemctl show -P MainPID moot-lan-ci | grep -qv '^0$'")
        owners = mootforge.succeed("find /var/lib/moot-lan-ci -printf '%u:%g\\n' | sort -u").split()
        assert owners == ["moot-lan:moot-lan"], owners
        mootforge.succeed("systemctl stop moot-lan-ci")
  '';
}

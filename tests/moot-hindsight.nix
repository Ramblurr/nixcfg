{ pkgs }:
let
  inherit (pkgs) lib;
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
  apiKey = "/run/hindsight-test/api-key";
  server = pkgs.writeText "hindsight-api.py" ''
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
in
pkgs.testers.runNixOSTest {
  name = "moot-hindsight";
  nodes.debord =
    { config, ... }:
    {
      imports = [
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/moot-lan-fronts.nix
        ../hosts/debord/moot-hindsight.nix
      ];
      options = {
        modules.services.hindsight = stub;
        sops = stub;
        environment.persistence = stub;
      };
      config = {
        environment.systemPackages = [
          pkgs.curl
          pkgs.python3
        ];
        modules.services.hindsight.ports.api = 8888;
        sops.secrets."hindsight/api-key".path = apiKey;
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        users.users.other-front = {
          isSystemUser = true;
          group = "other-front";
        };
        users.groups.other-front = { };
        systemd.services = {
          moot-lan-hindsight.wantedBy = lib.mkForce [ ];
          moot-hindsight-proxy.wantedBy = lib.mkForce [ ];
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
                    "api-key:${apiKey}"
                  ];
              message = "the proxy loads only Hindsight's API key, from the SOPS secret and not 1Password";
            }
          ];
      };
    };

  testScript = ''
    import json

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
        out = debord.succeed(f"{as_front} curl -s -D - -o /tmp/body -w '\\n%{{http_code}}' --unix-socket {sock} -H 'Authorization: Bearer stolen' -H 'Cookie: session=stolen' {user} {extra} {args}")
        headers, code = out.rsplit("\n", 1)
        body = debord.succeed("cat /tmp/body")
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

    debord.wait_for_unit("multi-user.target")
    debord.succeed(f"touch {requests} && chmod 0666 {requests}")
    debord.succeed(f"systemd-run --unit=hindsight-api python3 ${server} {requests}")
    debord.wait_for_open_port(8888, "127.0.0.1")

    with subtest("the proxy loads Hindsight's API key from the root-only secret"):
        debord.succeed(f"install -d -m 0700 $(dirname ${apiKey}) && printf '%s\\n' {injected} > ${apiKey} && chmod 0400 ${apiKey}")
        debord.succeed("systemctl start moot-hindsight-proxy")
        debord.wait_for_file(sock)

    with subtest("each member node reaches its own bank on the hooks' routes, with Hindsight's key and never the caller's"):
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

    with subtest("a member naming another bank is refused"):
        for user, other in [("wright-casey", "mycroft-viki"), ("wright-viki", "mycroft-casey"), ("wright-casey", "main"), ("wright-casey", "MYCROFT-CASEY"), ("wright-casey", "mycroft-casey-2")]:
            refused(user, [request(m, p, b) for m, p, b in routes(other) if p != "/v1/version"])

    with subtest("admin, edit, delete and every other route are refused, also on the member's own bank"):
        own = "/v1/default/banks/mycroft-casey"
        refused("wright-casey", [
            request("GET", "/v1/default/banks"),
            request("GET", "/version"),
            request("GET", "/health"),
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

    with subtest("callers that are no member node never reach Hindsight"):
        for user in [None, "", "homestead", "wright-unknown", "wright-casey,wright-viki"]:
            refused(user, [request(m, p, b) for m, p, b in routes("mycroft-casey")])

    with subtest("a request that carries an Origin is a browser's and is refused"):
        for origin in ["https://evil.example", "http://127.0.0.1:8888", "null"]:
            refused("wright-casey", [request(m, p, b) for m, p, b in routes("mycroft-casey")], origin=origin)

    with subtest("only moot-hindsight's ts-plug can reach the proxy's socket"):
        assert debord.succeed("systemctl show -P User moot-lan-hindsight").strip() == "moot-hindsight"
        assert debord.succeed("systemctl show -P Group moot-hindsight-proxy").strip() == "moot-hindsight"
        assert debord.succeed("stat -c %G /run/moot-hindsight-proxy").strip() == "moot-hindsight"
        before = len(recorded())
        for user in ["nobody", "other-front"]:
            debord.fail(f"runuser -u {user} -- curl -sf --unix-socket {sock} -X POST -H 'Tailscale-Node-User: wright-casey' {front}/v1/default/banks/mycroft-casey/memories/recall")
        assert len(recorded()) == before, recorded()[before:]
        listening = debord.succeed("ss -Hltn | awk '{print $4}'").split()
        assert [a for a in listening if not a.startswith("127.0.0.1:8888")] == [], listening

    with subtest("the key appears in no response, log or store path"):
        for r in responses:
            assert injected not in r, r
        journal = debord.succeed("journalctl -u moot-hindsight-proxy --no-pager -o cat")
        assert injected not in journal, journal
        leaked = debord.succeed(f"nix-store -qR /run/current-system | xargs grep -rlFs -e {injected} || true")
        assert leaked == "", leaked

    with subtest("the front is the moot-hindsight node, reaches the proxy's socket and names only the member nodes"):
        start = debord.succeed("systemctl show -P ExecStart moot-lan-hindsight").split("path=")[1].split(" ")[0]
        script = debord.succeed(f"cat {start}")
        for want in [
            "-hostname moot-hindsight ",
            "-advertise-tags tag:moot-hindsight ",
            f"-https-port 443:unix:{sock} ",
            "-node-user-tag tag:moot-homestead -node-users wright-casey,wright-viki",
        ]:
            assert want in script, script
  '';
}

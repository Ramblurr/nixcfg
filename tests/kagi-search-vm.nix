{ pkgs }:
let
  inherit (pkgs) lib;
  token = "vm-service-token";
  kagiKey = "vm-kagi-key";
  jq = lib.getExe pkgs.jq;
in
pkgs.testers.runNixOSTest {
  name = "kagi-search-service";
  nodes = {
    server =
      { config, ... }:
      {
        imports = [
          ../modules/motd.nix
          ../modules/services/caddy.nix
          ../modules/services/kagi-search.nix
        ];
        options.environment.persistence = lib.mkOption {
          type = lib.types.attrsOf lib.types.anything;
          default = { };
        };
        options.modules.services.onepassword-systemd-credentials = {
          enable = lib.mkEnableOption "fixture provider";
          consumers = lib.mkOption {
            type = lib.types.attrsOf (lib.types.attrsOf lib.types.str);
            default = { };
          };
        };
        config = {
          networking.extraHosts = "${config.networking.primaryIPAddress} search.example.test";
          modules.services.onepassword-systemd-credentials.enable = true;
          modules.services.caddy.edge = {
            certificateDomains = [ "example.test" ];
            acmeEmail = "admin@example.test";
          };
          modules.services.kagi-search = {
            enable = true;
            domain = "search.example.test";
            allowedRemoteIPs = [ "192.168.1.0/24" ];
            exemptAddresses = [ config.networking.primaryIPAddress ];
            dailyCap = 4;
            llm.url = "http://127.0.0.1:9100/v1";
            secrets = {
              kagiApiKey = "op://vault/kagi-search/api-key";
              serviceToken = "op://vault/kagi-search/service-token";
            };
          };
          environment.etc."kagi-search-test/kagi-api-key".text = kagiKey;
          environment.etc."kagi-search-test/service-token".text = token;
          environment.etc."kagi-search-test/desec-api-token".text = "desec-fixture";
          systemd.services.caddy-env-setup.serviceConfig.LoadCredential = [
            "DESEC_API_TOKEN:/etc/kagi-search-test/desec-api-token"
          ];
          systemd.services.kagi-search = {
            after = [ "kagi-stub.service" ];
            environment.KAGI_URL = "http://127.0.0.1:9100/api/v1/search";
            serviceConfig.LoadCredential = [
              "kagi-api-key:/etc/kagi-search-test/kagi-api-key"
              "service-token:/etc/kagi-search-test/service-token"
            ];
          };
          systemd.services.kagi-stub = {
            wantedBy = [ "multi-user.target" ];
            serviceConfig.ExecStart = "${lib.getExe pkgs.python3} ${./kagi-search-stub.py} 9100 /tmp/stub.log";
          };
          services.caddy.globalConfig = lib.mkForce ''
            log {
              ${config.services.caddy.logFormat}
            }
            auto_https disable_redirects
            skip_install_trust
            cert_issuer internal
          '';
          environment.systemPackages = [ pkgs.curl ];
        };
      };
    client =
      { nodes, ... }:
      {
        networking.extraHosts = "${nodes.server.networking.primaryIPAddress} search.example.test";
        environment.systemPackages = [ pkgs.curl ];
      };
  };
  testScript =
    { nodes, ... }:
    let
      consumers = nodes.server.modules.services.onepassword-systemd-credentials.consumers.kagi-search;
    in
    assert
      consumers == {
        kagi-api-key = "op://vault/kagi-search/api-key";
        service-token = "op://vault/kagi-search/service-token";
      };
    ''
      import json

      def search(machine, query, headers=""):
          out = machine.succeed(f"curl -sSk {headers} -w '\\n%{{http_code}}' 'https://search.example.test/search?{query}'")
          body, status = out.rsplit("\n", 1)
          return int(status), (json.loads(body) if body.startswith("{") else None)

      start_all()
      server.wait_for_unit("kagi-stub.service")
      server.wait_for_unit("kagi-search.service")
      server.wait_for_open_port(10026)
      server.wait_for_unit("caddy.service")
      server.wait_for_open_port(443)
      server.wait_until_succeeds("curl -sSfk -o /dev/null https://search.example.test/healthz")
      client.wait_for_unit("multi-user.target")

      with subtest("the server's own address needs no token"):
          status, body = search(server, "q=the+band&format=json&time_range=week")
          assert status == 200, status
          assert len(body["results"]) == 10, body
          assert body["infoboxes"][0]["content"] == "The band formed in 1990, per example.test.", body
          kagi = json.loads(server.succeed("grep api/v1/search /tmp/stub.log | tail -1"))
          assert kagi["body"]["lens"] == {"time_relative": "week"}, kagi
          assert kagi["authorization"] == "Bearer ${kagiKey}", kagi

      with subtest("another machine needs the token"):
          assert search(client, "q=x")[0] == 401
          assert search(client, "q=x", "-H 'X-Forwarded-For: ${nodes.server.networking.primaryIPAddress}'")[0] == 401
          assert search(client, "q=x&token=wrong")[0] == 401
          status, body = search(client, "q=x&engines=kagi", "-H 'Authorization: Bearer ${token}'")
          assert status == 200 and body["infoboxes"] == [], body
          status, body = search(client, "q=x&engines=kagi-extract&token=${token}")
          assert status == 200 and body["infoboxes"][0]["content"], body
          assert server.succeed("grep api/v1/search /tmp/stub.log | tail -1 | ${jq} -c .body.extract").strip() == '{"count":3,"timeout":4}'
          assert search(client, "q=x&engines=bing&token=${token}")[0] == 400
          client.fail("curl -sS --connect-timeout 3 http://search.example.test:10026/healthz")

      with subtest("the daily cap empties results"):
          status, body = search(client, "q=x&engines=kagi&token=${token}")
          assert status == 200 and len(body["results"]) == 10, body
          status, body = search(client, "q=x&engines=kagi&token=${token}")
          assert status == 200 and body["results"] == [], body

      with subtest("the token stays out of the journal and the unit is confined"):
          server.fail("journalctl -u kagi-search -u caddy --no-pager | grep -F ${token}")
          server.fail("journalctl -u kagi-search --no-pager | grep -F ${kagiKey}")
          server.succeed("test \"$(systemctl show kagi-search -p DynamicUser --value)\" = yes")
          pid = server.succeed("systemctl show kagi-search -p MainPID --value").strip()
          server.succeed(f"grep -q 'NoNewPrivs:.*1' /proc/{pid}/status")
          server.fail("grep -F ${token} $(readlink -f /etc/systemd/system/kagi-search.service)")

      with subtest("with the backend down, Caddy's logs drop query credentials"):
          server.succeed("systemctl stop kagi-search")
          status, _ = search(client, "q=backend-down&token=${token}&apiKey=api-key-fixture&t=subsonic-t-fixture&s=subsonic-s-fixture")
          assert status == 502, status
          server.wait_until_succeeds("journalctl -u caddy --no-pager | grep -F backend-down", timeout=30)
          server.wait_until_succeeds("grep -F backend-down /var/log/caddy/access.log", timeout=30)
          for secret in ["${token}", "api-key-fixture", "subsonic-t-fixture", "subsonic-s-fixture"]:
              server.fail(f"journalctl -u caddy --no-pager | grep -F {secret}")
              server.fail(f"grep -F {secret} /var/log/caddy/access.log")
          server.succeed("journalctl -u caddy --no-pager | grep -F '\"uri\":\"/search?q=backend-down\"'")
    '';
}

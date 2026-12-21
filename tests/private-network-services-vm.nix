{ pkgs }:
let
  inherit (pkgs) lib;
  token = "vm-service-token";
  kagiKey = "vm-kagi-key";
  jq = lib.getExe pkgs.jq;
  editor = pkgs.callPackage ../pkgs/dependency-mirror.nix { };
  fdroidFixture =
    pkgs.runCommand "fdroid-repo-fixture"
      {
        nativeBuildInputs = [
          pkgs.apksigner
          pkgs.jdk_headless
        ];
      }
      ''
        mkdir -p $out/bin $out/secrets
        keytool -genkeypair -keystore repo.jks -storetype JKS -storepass repo-pass -keypass repo-pass \
          -alias fdroid -keyalg RSA -keysize 2048 -validity 3650 -dname CN=repo 2>/dev/null
        base64 -w0 repo.jks > $out/secrets/keystore
        printf repo-pass > $out/secrets/password
        keytool -exportcert -alias fdroid -keystore repo.jks -storepass repo-pass \
          | sha256sum | cut -c1-64 | tr a-f A-F | tr -d '\n' > $out/secrets/fingerprint
        keytool -genkeypair -keystore app.jks -storepass app-pass -keypass app-pass \
          -alias app -keyalg RSA -keysize 2048 -validity 3650 -dname CN=app 2>/dev/null
        apksigner sign --ks app.jks --ks-pass pass:app-pass --out $out/app.apk \
          ${pkgs.fdroidserver.src}/tests/repo/com.politedroid_4.apk
        cat > $out/bin/op <<EOF
        #!${pkgs.runtimeShell}
        cat $out/secrets/\''${3##*/}
        EOF
        cat > $out/bin/ssh <<'EOF'
        #!${pkgs.runtimeShell}
        shift
        exec ${pkgs.runtimeShell} -c "$*"
        EOF
        chmod +x $out/bin/*
      '';
  certificates =
    pkgs.runCommand "immich-ml-proxy-test-certificates"
      {
        nativeBuildInputs = [ pkgs.openssl ];
      }
      ''
        mkdir -p "$out"
        openssl req -x509 -newkey rsa:2048 -nodes -days 365 \
          -subj /CN=immich-ml-test-ca \
          -keyout "$out/ca-key.pem" -out "$out/ca.pem" >/dev/null 2>&1
        openssl req -x509 -newkey rsa:2048 -nodes -days 1 \
          -subj /CN=wrong-immich-ml-test-ca \
          -keyout "$out/wrong-ca-key.pem" -out "$out/wrong-ca.pem" >/dev/null 2>&1

        issue_certificate() {
          name=$1
          extended_key_usage=$2
          subject_alt_name=$3
          validity_days=$4
          openssl req -newkey rsa:2048 -nodes -subj "/CN=$name" \
            -keyout "$out/$name-key.pem" -out "$out/$name.csr" >/dev/null 2>&1
          {
            printf 'basicConstraints=CA:FALSE\n'
            printf 'keyUsage=digitalSignature,keyEncipherment\n'
            printf 'extendedKeyUsage=%s\n' "$extended_key_usage"
            if [ -n "$subject_alt_name" ]; then
              printf 'subjectAltName=%s\n' "$subject_alt_name"
            fi
          } > "$out/$name.ext"
          openssl x509 -req -days "$validity_days" -sha256 \
            -in "$out/$name.csr" -CA "$out/ca.pem" -CAkey "$out/ca-key.pem" \
            -CAcreateserial -extfile "$out/$name.ext" -out "$out/$name.pem" >/dev/null 2>&1
        }

        issue_certificate server serverAuth DNS:immich-ml.test 40
        issue_certificate wrong-server serverAuth DNS:wrong-name.test 40
        issue_certificate authorized-client clientAuth "" 40
        issue_certificate replacement-client clientAuth "" 40
        issue_certificate expiring-client clientAuth "" 1
        issue_certificate expired-client clientAuth "" 0
        issue_certificate rogue-client clientAuth "" 40
      '';
  provisionCertificates = serviceName: {
    systemd.services.immich-ml-test-certificates = {
      wantedBy = [ "multi-user.target" ];
      before = [ "${serviceName}.service" ];
      serviceConfig = {
        RemainAfterExit = true;
        Type = "oneshot";
      };
      script = ''
        install -d -m 0700 /run/immich-ml-test-certificates
        install -m 0444 ${certificates}/ca.pem /run/immich-ml-test-certificates/ca.pem
        install -m 0444 ${certificates}/server.pem /run/immich-ml-test-certificates/server.pem
        install -m 0400 ${certificates}/server-key.pem /run/immich-ml-test-certificates/server-key.pem
        install -m 0444 ${certificates}/wrong-server.pem /run/immich-ml-test-certificates/wrong-server.pem
        install -m 0400 ${certificates}/wrong-server-key.pem /run/immich-ml-test-certificates/wrong-server-key.pem
        install -m 0444 ${certificates}/authorized-client.pem /run/immich-ml-test-certificates/authorized-client.pem
        install -m 0400 ${certificates}/authorized-client-key.pem /run/immich-ml-test-certificates/authorized-client-key.pem
        install -m 0444 ${certificates}/rogue-client.pem /run/immich-ml-test-certificates/rogue-client.pem
        install -m 0400 ${certificates}/rogue-client-key.pem /run/immich-ml-test-certificates/rogue-client-key.pem
        install -m 0444 ${certificates}/replacement-client.pem /run/immich-ml-test-certificates/replacement-client.pem
        install -m 0400 ${certificates}/replacement-client-key.pem /run/immich-ml-test-certificates/replacement-client-key.pem
        install -m 0444 ${certificates}/expiring-client.pem /run/immich-ml-test-certificates/expiring-client.pem
        install -m 0444 ${certificates}/expired-client.pem /run/immich-ml-test-certificates/expired-client.pem
        install -m 0400 ${certificates}/expired-client-key.pem /run/immich-ml-test-certificates/expired-client-key.pem
        install -m 0444 ${certificates}/wrong-ca.pem /run/immich-ml-test-certificates/wrong-ca.pem
        printf 'synthetic-token\n' > /run/immich-ml-test-certificates/gatus-token
        chmod 0400 /run/immich-ml-test-certificates/gatus-token
      '';
    };
    systemd.services.${serviceName} = {
      requires = [ "immich-ml-test-certificates.service" ];
      after = [ "immich-ml-test-certificates.service" ];
    };
  };
in
pkgs.testers.runNixOSTest {
  name = "private-network-services";
  nodes = {
    server =
      { config, ... }:
      {
        imports = [
          ../modules/motd.nix
          ../modules/services/caddy.nix
          ../modules/services/kagi-search.nix
          ../modules/services/code-search-mcp.nix
          ../modules/services/neogrok.nix
          ../modules/services/immich-ml-proxy.nix
          ../modules/services/fdroid-repo.nix
          (provisionCertificates "immich-ml-server-proxy")
        ];
        options = {
          environment.persistence = lib.mkOption {
            type = lib.types.attrsOf lib.types.anything;
            default = { };
          };
          modules.services.onepassword-systemd-credentials = {
            enable = lib.mkEnableOption "fixture provider";
            consumers = lib.mkOption {
              type = lib.types.attrsOf (lib.types.attrsOf lib.types.str);
              default = { };
            };
          };
          modules.services.dependency-mirror = {
            enable = lib.mkEnableOption "fixture mirrors";
            domain = lib.mkOption { type = lib.types.str; };
            port = lib.mkOption {
              type = lib.types.port;
              default = 8084;
            };
            cgitPort = lib.mkOption {
              type = lib.types.port;
              default = 8085;
            };
            listenAddress = lib.mkOption {
              type = lib.types.str;
              default = "127.0.0.1";
            };
          };
        };
        config = {
          virtualisation.cores = 4;
          virtualisation.memorySize = 3072;
          networking.firewall.enable = true;
          networking.firewall.allowedTCPPorts = [
            80
            443
          ];
          networking.extraHosts = ''
            ${config.networking.primaryIPAddress} search.example.test fdroid.example.test
            127.0.0.1 src.example.test
          '';
          modules.services.onepassword-systemd-credentials.enable = true;
          modules.services.caddy.edge = {
            certificateDomains = [ "example.test" ];
            acmeEmail = "admin@example.test";
            certificateIssuer = "internal";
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
          modules.services.dependency-mirror = {
            enable = true;
            domain = "src.example.test";
          };
          modules.services.caddy.routes.dependency-mirror.publicHost = "src-https.example.test";
          modules.services.fdroid-repo = {
            enable = true;
            domain = "fdroid.example.test";
            allowedRemoteIPs = [ "192.168.1.1/32" ];
            owner = "publisher";
          };
          users.users.publisher.isNormalUser = true;
          modules.services.neogrok.enable = true;
          modules.services.code-search-mcp.enable = true;
          modules.services.immich-ml-proxy = {
            enable = true;
            role = "server";
            listenAddress = "0.0.0.0";
            serverName = "immich-ml.test";
            allowedSourceAddresses = [
              "192.168.1.1"
              "2001:db8:1::1"
            ];
            credentials = {
              ca = "/run/immich-ml-test-certificates/ca.pem";
              certificate = "/run/immich-ml-test-certificates/server.pem";
              privateKey = "/run/immich-ml-test-certificates/server-key.pem";
            };
            authorizedClientCertificates."authorized-client.pem" =
              "/run/immich-ml-test-certificates/authorized-client.pem";
            authorizedClientCertificates."expired-client.pem" =
              "/run/immich-ml-test-certificates/expired-client.pem";
            monitoredCertificates = {
              "server.pem" = "/run/immich-ml-test-certificates/server.pem";
              "authorized-client.pem" = "/run/immich-ml-test-certificates/authorized-client.pem";
              "expiring-client.pem" = "/run/immich-ml-test-certificates/expiring-client.pem";
            };
          };
          environment.etc."kagi-search-test/kagi-api-key".text = kagiKey;
          environment.etc."kagi-search-test/service-token".text = token;
          environment.etc."kagi-search-test/desec-api-token".text = "desec-fixture";
          users.groups.dependency-mirror = { };
          users.users.dependency-mirror = {
            isSystemUser = true;
            group = "dependency-mirror";
          };
          systemd.tmpfiles.rules = [
            "d /var/lib/dependency-mirror 0750 dependency-mirror dependency-mirror -"
            "d /var/lib/dependency-mirror/repos 0750 dependency-mirror dependency-mirror -"
          ];
          systemd.services = {
            caddy-env-setup.serviceConfig.LoadCredential = [
              "DESEC_API_TOKEN:/etc/kagi-search-test/desec-api-token"
            ];
            kagi-search = {
              after = [ "kagi-stub.service" ];
              environment.KAGI_URL = "http://127.0.0.1:9100/api/v1/search";
              serviceConfig.LoadCredential = [
                "kagi-api-key:/etc/kagi-search-test/kagi-api-key"
                "service-token:/etc/kagi-search-test/service-token"
              ];
            };
            kagi-stub = {
              wantedBy = [ "multi-user.target" ];
              serviceConfig.ExecStart = "${lib.getExe pkgs.python3} ${./kagi-search-stub.py} 9100 /tmp/stub.log";
            };
            code-search-mcp.wantedBy = lib.mkForce [ ];
            dependency-mirror = {
              wantedBy = [ "multi-user.target" ];
              serviceConfig = {
                User = "dependency-mirror";
                Group = "dependency-mirror";
                ExecStart = "${lib.getExe editor} serve --state-dir /var/lib/dependency-mirror --bind 127.0.0.1 --port 8084 --cgit-url http://src.example.test/ --base-path /edit --public-origin http://src.example.test";
              };
            };
            immich-ml-test-backend = {
              wantedBy = [ "multi-user.target" ];
              serviceConfig = {
                ExecStart = "${pkgs.python3}/bin/python -m http.server 3003 --bind 127.0.0.1";
                DynamicUser = true;
              };
            };
            immich-ml-server-proxy-certificate-expiry.serviceConfig.LoadCredential = [
              "gatus-token:/run/immich-ml-test-certificates/gatus-token"
            ];
          };
          systemd.timers.neogrok-index.wantedBy = lib.mkForce [ ];
          services.caddy = {
            globalConfig = "skip_install_trust";
            extraConfig = ''
              http://src.example.test {
                ${config.modules.services.caddy.routes.dependency-mirror.handlerConfig}
                handle /edit/* {
                  reverse_proxy 127.0.0.1:8084
                }
                handle {
                  respond "cgit fixture"
                }
              }
            '';
          };
          environment.systemPackages = [
            pkgs.curl
            pkgs.fdroid-publish
            pkgs.git
            pkgs.python3
            pkgs.util-linux
          ];
        };
      };
    client =
      { nodes, ... }:
      {
        imports = [
          ../modules/motd.nix
          ../modules/services/immich-ml-proxy.nix
          (provisionCertificates "immich-ml-client-proxy")
        ];
        virtualisation.cores = 2;
        networking.extraHosts = "${nodes.server.networking.primaryIPAddress} search.example.test fdroid.example.test";
        environment.systemPackages = [ pkgs.curl ];
        users.users = {
          immich = {
            isSystemUser = true;
            group = "immich";
            uid = 3024;
          };
          unrelated = {
            isSystemUser = true;
            group = "unrelated";
            uid = 3025;
          };
        };
        users.groups = {
          immich.gid = 3024;
          unrelated.gid = 3025;
        };
        modules.services.immich-ml-proxy = {
          enable = true;
          role = "client";
          upstreamAddress = "192.168.1.2";
          upstreamPort = 3443;
          serverName = "immich-ml.test";
          allowedUser = "immich";
          credentials = {
            ca = "/run/immich-ml-test-certificates/ca.pem";
            certificate = "/run/immich-ml-test-certificates/authorized-client.pem";
            privateKey = "/run/immich-ml-test-certificates/authorized-client-key.pem";
          };
        };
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
      server.wait_for_unit("immich-ml-server-proxy.service")
      server.wait_for_unit("immich-ml-test-backend.service")
      server.wait_for_unit("dependency-mirror.service")
      server.wait_for_open_port(8084)
      server.wait_until_succeeds("curl -sSfk -o /dev/null https://search.example.test/healthz")
      client.wait_for_unit("immich-ml-client-proxy.service")
      client.wait_for_unit("multi-user.target")

      # ---- kagi-search ----
      with subtest("kagi: the server's own address needs no token"):
          status, body = search(server, "q=the+band&format=json&time_range=week")
          assert status == 200, status
          assert len(body["results"]) == 10, body
          assert body["infoboxes"][0]["content"] == "The band formed in 1990, per example.test.", body
          kagi = json.loads(server.succeed("grep api/v1/search /tmp/stub.log | tail -1"))
          assert kagi["body"]["lens"] == {"time_relative": "week"}, kagi
          assert kagi["authorization"] == "Bearer ${kagiKey}", kagi

      with subtest("kagi: another machine needs the token"):
          assert search(client, "q=x")[0] == 401
          assert search(client, "q=x", "-H 'X-Forwarded-For: ${nodes.server.networking.primaryIPAddress}'")[0] == 401
          assert search(client, "q=x&token=wrong")[0] == 401
          status, body = search(client, "q=x&engines=kagi", "-H 'Authorization: Bearer ${token}'")
          assert status == 200 and body["infoboxes"] == [], body
          status, body = search(client, "q=x&engines=kagi-extract&token=${token}")
          assert status == 200 and body["infoboxes"][0]["content"], body
          assert server.succeed("grep api/v1/search /tmp/stub.log | tail -1 | ${jq} -c .body.extract").strip() == '{"count":3,"timeout":4}'
          assert search(client, "q=x&engines=bing&token=${token}")[0] == 400
          client.fail("curl -sS --connect-timeout 2 http://search.example.test:10026/healthz")

      with subtest("kagi: the daily cap empties results"):
          status, body = search(client, "q=x&engines=kagi&token=${token}")
          assert status == 200 and len(body["results"]) == 10, body
          status, body = search(client, "q=x&engines=kagi&token=${token}")
          assert status == 200 and body["results"] == [], body

      with subtest("kagi: the token stays out of the journal and the unit is confined"):
          server.fail("journalctl -u kagi-search -u caddy --no-pager | grep -F ${token}")
          server.fail("journalctl -u kagi-search --no-pager | grep -F ${kagiKey}")
          server.succeed("test \"$(systemctl show kagi-search -p DynamicUser --value)\" = yes")
          pid = server.succeed("systemctl show kagi-search -p MainPID --value").strip()
          server.succeed(f"grep -q 'NoNewPrivs:.*1' /proc/{pid}/status")
          server.fail("grep -F ${token} $(readlink -f /etc/systemd/system/kagi-search.service)")

      with subtest("kagi: with the backend down, Caddy's logs drop query credentials"):
          server.succeed("systemctl stop kagi-search")
          status, _ = search(client, "q=backend-down&token=${token}&apiKey=api-key-fixture&t=subsonic-t-fixture&s=subsonic-s-fixture")
          assert status == 502, status
          server.wait_until_succeeds("journalctl -u caddy --no-pager | grep -F backend-down", timeout=30)
          server.wait_until_succeeds("grep -F backend-down /var/log/caddy/access.log", timeout=30)
          for secret in ["${token}", "api-key-fixture", "subsonic-t-fixture", "subsonic-s-fixture"]:
              server.fail(f"journalctl -u caddy --no-pager | grep -F {secret}")
              server.fail(f"grep -F {secret} /var/log/caddy/access.log")
          server.succeed("journalctl -u caddy --no-pager | grep -F '\"uri\":\"/search?q=backend-down\"'")

      # ---- code-search-mcp ----
      with subtest("code-search-mcp: indexes mirror, serves MCP locally, blocks remote clients"):
          server.succeed("mkdir -p /tmp/work /var/lib/dependency-mirror/repos/github.com/test")
          server.succeed("git -C /tmp/work init -q -b main; git -C /tmp/work config user.name Fixture; git -C /tmp/work config user.email fixture@example.test")
          server.succeed("printf 'package main\\nfunc DemoSymbol() {}\\n' > /tmp/work/main.go; git -C /tmp/work add main.go; git -C /tmp/work commit -qm initial; git -C /tmp/work tag v1.0.0")
          server.succeed("git clone -q --bare /tmp/work /var/lib/dependency-mirror/repos/github.com/test/demo.git; chown -R dependency-mirror:dependency-mirror /var/lib/dependency-mirror")
          revision = server.succeed("git --git-dir=/var/lib/dependency-mirror/repos/github.com/test/demo.git rev-parse HEAD").strip()
          server.succeed("systemctl start neogrok-index.service")
          server.wait_for_unit("neogrok.service")
          server.wait_until_succeeds("curl -fsS -H 'Content-Type: application/json' -d '{}' http://127.0.0.1:3081/search/api/list | ${pkgs.python3}/bin/python -c 'import json,sys; assert len(json.load(sys.stdin)[\"results\"][\"repositories\"]) == 1'")
          server.succeed("systemctl start code-search-mcp.service")
          server.wait_for_open_port(3082)
          server.succeed("${pkgs.python3}/bin/python ${./code-search-mcp-client.py} http://src.example.test github.com/test/demo " + revision)
          server.succeed("curl -fsS http://src.example.test/ | grep 'cgit fixture'")
          server.succeed("curl -fsS http://src.example.test/edit/ >/dev/null")
          server.succeed("curl -fsSL http://src.example.test/search/ >/dev/null")
          client.succeed("test $(curl -s -o /dev/null -w '%{http_code}' -H 'Host: src.example.test' -H 'X-Forwarded-For: 127.0.0.1' http://server/mcp) = 403")
          client.fail("curl --connect-timeout 2 http://server:3082/mcp")
          pid = server.succeed("systemctl show code-search-mcp -p MainPID --value").strip()
          server.fail("nsenter -t " + pid + " -m -- touch /var/lib/dependency-mirror/repos/write-probe")
          server.succeed("test $(systemctl show code-search-mcp -p MemoryMax --value) = 1073741824")
          server.succeed("test $(systemctl show code-search-mcp -p TasksMax --value) = 128")
          server.succeed("grep -q 'NoNewPrivs:.*1' /proc/" + pid + "/status")
          server.succeed("test -f /var/lib/code-search-mcp/catalog.sqlite; systemctl is-active code-search-mcp neogrok zoekt caddy")

      with subtest("fdroid-repo: owner publishes, Caddy serves only the current repo to allowed peers"):
          def fdroid_status(machine, path, extra=""):
              return machine.succeed("curl -sk --path-as-is -o /dev/null -w '%{http_code}' " + extra + " https://fdroid.example.test" + path)

          assert fdroid_status(client, "/repo/entry.jar") == "404"
          server.succeed(
              "echo yes | runuser -u publisher -- env HOME=/home/publisher XDG_RUNTIME_DIR=/tmp "
              "PATH=${fdroidFixture}/bin:/run/current-system/sw/bin "
              "fdroid-publish --catalog /home/publisher/catalog --repo-url https://fdroid.example.test/repo "
              "--remote local ${fdroidFixture}/app.apk"
          )
          entry = server.succeed("sha256sum /var/lib/fdroid/current/repo/entry.jar").split()[0]
          assert entry in client.succeed("curl -skf https://fdroid.example.test/repo/entry.jar | sha256sum")
          client.succeed("curl -skf https://fdroid.example.test/repo/com.politedroid_4.apk | cmp - ${fdroidFixture}/app.apk")
          assert client.succeed("curl -sk -o /dev/null -w '%{redirect_url}' https://fdroid.example.test/").endswith("/repo/")
          client.succeed("curl -skf https://fdroid.example.test/repo/ | grep -F 'https://fdroid.example.test/repo?fingerprint='")
          for path in ["/SHA256SUMS", "/current/SHA256SUMS", "/releases/", "/staging/", "/repo/../SHA256SUMS", "/repo/status/update.json"]:
              assert fdroid_status(client, path) == "404", path
          assert fdroid_status(client, "/repo/entry.jar", "-X PUT --data probe") == "405"
          assert fdroid_status(client, "/repo/probe", "-X PUT --data probe") == "404"
          assert entry in server.succeed("sha256sum /var/lib/fdroid/current/repo/entry.jar")
          server.succeed("test ! -e /var/lib/fdroid/current/repo/probe")
          server.fail("runuser -u caddy -- touch /var/lib/fdroid/current/repo/probe")
          assert fdroid_status(server, "/repo/entry.jar") == "403"

      # ---- immich-ml-proxy ----
      with subtest("immich-ml-proxy: mTLS, expiry check, UID isolation, IP allowlist, rotation"):
          server.fail("systemctl start immich-ml-server-proxy-certificate-expiry.service")
          server.succeed("systemctl is-failed immich-ml-server-proxy-certificate-expiry.service")
          server.succeed("install -m 0444 /run/immich-ml-test-certificates/replacement-client.pem /run/immich-ml-test-certificates/expiring-client.pem")
          server.succeed("systemctl reset-failed immich-ml-server-proxy-certificate-expiry.service")
          server.succeed("systemctl start immich-ml-server-proxy-certificate-expiry.service")

          client.succeed("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 10 http://127.0.0.1:3004/ >/dev/null")

          client.succeed("install -m 0444 /run/immich-ml-test-certificates/wrong-ca.pem /run/immich-ml-test-certificates/ca.pem")
          client.succeed("systemctl restart immich-ml-client-proxy.service")
          client.fail("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 5 http://127.0.0.1:3004/ >/dev/null")
          client.succeed("install -m 0444 ${certificates}/ca.pem /run/immich-ml-test-certificates/ca.pem")
          client.succeed("systemctl restart immich-ml-client-proxy.service")
          client.wait_until_succeeds("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 5 http://127.0.0.1:3004/ >/dev/null", timeout=5)

          server.succeed("install -m 0444 /run/immich-ml-test-certificates/wrong-server.pem /run/immich-ml-test-certificates/server.pem")
          server.succeed("install -m 0400 /run/immich-ml-test-certificates/wrong-server-key.pem /run/immich-ml-test-certificates/server-key.pem")
          server.succeed("systemctl restart immich-ml-server-proxy.service")
          client.fail("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 5 http://127.0.0.1:3004/ >/dev/null")
          server.succeed("install -m 0444 ${certificates}/server.pem /run/immich-ml-test-certificates/server.pem")
          server.succeed("install -m 0400 ${certificates}/server-key.pem /run/immich-ml-test-certificates/server-key.pem")
          server.succeed("systemctl restart immich-ml-server-proxy.service")
          client.wait_until_succeeds("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 5 http://127.0.0.1:3004/ >/dev/null", timeout=5)
          client.fail("runuser -u unrelated -- curl --noproxy '*' --fail --silent --max-time 2 http://127.0.0.1:3004/ >/dev/null")
          client.fail("runuser -u unrelated -- curl --noproxy '*' --fail --silent --max-time 2 http://[::1]:3004/ >/dev/null")

          client.fail("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem https://immich-ml.test:3443/ >/dev/null")
          client.fail("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/rogue-client.pem --key /run/immich-ml-test-certificates/rogue-client-key.pem https://immich-ml.test:3443/ >/dev/null")
          client.fail("curl --noproxy '*' --fail --silent --max-time 5 --connect-to wrong-name.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/authorized-client.pem --key /run/immich-ml-test-certificates/authorized-client-key.pem https://wrong-name.test:3443/ >/dev/null")
          client.fail("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/wrong-ca.pem --cert /run/immich-ml-test-certificates/authorized-client.pem --key /run/immich-ml-test-certificates/authorized-client-key.pem https://immich-ml.test:3443/ >/dev/null")
          client.fail("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/expired-client.pem --key /run/immich-ml-test-certificates/expired-client-key.pem https://immich-ml.test:3443/ >/dev/null")
          client.succeed("ip address add 192.168.1.3/24 dev eth1")
          client.fail("curl --interface 192.168.1.3 --noproxy '*' --fail --silent --max-time 2 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/authorized-client.pem --key /run/immich-ml-test-certificates/authorized-client-key.pem https://immich-ml.test:3443/ >/dev/null")
          client.succeed("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/authorized-client.pem --key /run/immich-ml-test-certificates/authorized-client-key.pem https://immich-ml.test:3443/ >/dev/null")

          server.succeed("install -m 0444 /run/immich-ml-test-certificates/replacement-client.pem /run/immich-ml-test-certificates/authorized-client.pem")
          server.succeed("systemctl restart immich-ml-server-proxy.service")
          client.fail("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/authorized-client.pem --key /run/immich-ml-test-certificates/authorized-client-key.pem https://immich-ml.test:3443/ >/dev/null")
          client.fail("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 5 http://127.0.0.1:3004/ >/dev/null")
          client.succeed("install -m 0444 /run/immich-ml-test-certificates/replacement-client.pem /run/immich-ml-test-certificates/authorized-client.pem")
          client.succeed("install -m 0400 /run/immich-ml-test-certificates/replacement-client-key.pem /run/immich-ml-test-certificates/authorized-client-key.pem")
          client.succeed("systemctl restart immich-ml-client-proxy.service")
          client.wait_until_succeeds("runuser -u immich -- curl --noproxy '*' --fail --silent --max-time 5 http://127.0.0.1:3004/ >/dev/null", timeout=5)
          client.succeed("curl --noproxy '*' --fail --silent --max-time 5 --connect-to immich-ml.test:3443:192.168.1.2:3443 --cacert /run/immich-ml-test-certificates/ca.pem --cert /run/immich-ml-test-certificates/replacement-client.pem --key /run/immich-ml-test-certificates/replacement-client-key.pem https://immich-ml.test:3443/ >/dev/null")
    '';
}

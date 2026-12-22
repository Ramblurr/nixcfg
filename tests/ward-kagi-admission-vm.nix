{ pkgs }:
let
  inherit (pkgs) lib;
  token = "vm-service-token";
  addr = {
    dewey = "172.20.20.3";
    ward = "172.20.20.27";
    otherSvc = "172.20.20.99";
    deweyPrim = "10.9.4.17";
    prim = "10.9.4.50";
  };
  privateRemoteIPs = [
    "10.9.4.0/22"
    "10.9.8.0/23"
    "100.64.0.0/10"
  ];
in
pkgs.testers.runNixOSTest {
  name = "ward-kagi-admission";

  nodes.dewey =
    { ... }:
    {
      imports = [
        ../modules/motd.nix
        ../modules/services/caddy.nix
        ../modules/services/kagi-search.nix
        (import ../hosts/dewey/household-swamp.nix "ward")
      ];
      options = {
        site.net = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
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
      };
      config = {
        site.net.svc.hosts4.ward = [ addr.ward ];
        networking.interfaces.eth1.ipv4.addresses = [
          {
            address = addr.dewey;
            prefixLength = 24;
          }
          {
            address = addr.deweyPrim;
            prefixLength = 22;
          }
        ];
        networking.firewall.allowedTCPPorts = [ 443 ];
        modules.services.onepassword-systemd-credentials.enable = true;
        modules.services.caddy = {
          edge = {
            certificateDomains = [ "example.test" ];
            acmeEmail = "admin@example.test";
            certificateIssuer = "internal";
          };
          routes.unrelated = {
            publicHost = "radio.example.test";
            allowedRemoteIPs = privateRemoteIPs;
            upstream = "http://127.0.0.1:9101";
          };
        };
        modules.services.kagi-search = {
          enable = true;
          domain = "search.example.test";
          allowedRemoteIPs = privateRemoteIPs;
          llm.url = null;
          secrets = {
            kagiApiKey = "op://vault/kagi-search/api-key";
            serviceToken = "op://vault/kagi-search/service-token";
          };
        };
        environment.etc."kagi-search-test/kagi-api-key".text = "vm-kagi-key";
        environment.etc."kagi-search-test/service-token".text = token;
        environment.etc."kagi-search-test/desec-api-token".text = "desec-fixture";
        services.caddy.globalConfig = "skip_install_trust";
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
          unrelated = {
            wantedBy = [ "multi-user.target" ];
            serviceConfig = {
              ExecStart = "${lib.getExe pkgs.python3} -m http.server 9101 --bind 127.0.0.1";
              DynamicUser = true;
            };
          };
        };
      };
    };

  nodes.ward = {
    networking.interfaces.eth1.ipv4.addresses = [
      {
        address = addr.ward;
        prefixLength = 24;
      }
      {
        address = addr.otherSvc;
        prefixLength = 24;
      }
      {
        address = addr.prim;
        prefixLength = 22;
      }
    ];
    environment.systemPackages = [ pkgs.curl ];
  };

  testScript = ''
    def status(source, host, query="", headers=""):
        return int(ward.succeed(
            f"curl -sk --interface {source} --resolve {host}:443:${addr.dewey} {headers}"
            f" -o /dev/null -w '%{{http_code}}' 'https://{host}/{query}'"
        ))

    def expect(got, want):
        assert got == want, f"got {got}, want {want}"

    start_all()
    dewey.wait_for_unit("kagi-search.service")
    dewey.wait_for_unit("unrelated.service")
    dewey.wait_for_unit("caddy.service")
    dewey.wait_for_open_port(443)
    ward.wait_for_unit("multi-user.target")
    ward.wait_until_succeeds("curl -sk --interface ${addr.ward} --resolve search.example.test:443:${addr.dewey} -o /dev/null https://search.example.test/healthz")

    with subtest("a prim address keeps both routes"):
        expect(status("${addr.prim}", "search.example.test", "search?q=x"), 401)
        expect(status("${addr.prim}", "radio.example.test"), 200)

    with subtest("ward's svc address reaches the Kagi route, which still asks for the token"):
        expect(status("${addr.ward}", "search.example.test", "search?q=x"), 401)
        expect(status("${addr.ward}", "search.example.test", "search?q=x&engines=kagi", "-H 'Authorization: Bearer ${token}'"), 200)
        dewey.succeed("grep -q api/v1/search /tmp/stub.log")

    with subtest("ward's svc address gets no other gated route"):
        expect(status("${addr.ward}", "radio.example.test"), 403)

    with subtest("another svc address gets neither"):
        expect(status("${addr.otherSvc}", "search.example.test", "search?q=x", "-H 'Authorization: Bearer ${token}'"), 403)
        expect(status("${addr.otherSvc}", "radio.example.test"), 403)
  '';
}

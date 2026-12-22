{ pkgs }:
let
  inherit (pkgs) lib;
  share = "/run/optional-host-secrets";
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };

  addr = {
    connect = "10.9.8.22";
    deweyMgmt = "10.9.8.14";
    deweyPrim = "10.9.4.17";
    deweySvc = "172.20.20.3";
    printer = "10.9.4.21";
    laserPrinter = "10.9.5.1";
    resolver = "172.20.20.1";
    otherLan = "10.9.8.99";
    registry = "198.51.100.20";
  };
  lanAddresses = lib.attrValues addr;
  lanCidrs = [
    "10.0.0.0/8"
    "172.16.0.0/12"
    "198.51.100.0/24"
  ];

  certs = pkgs.runCommand "ward-routes-certs" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out && cd $out
    openssl req -x509 -newkey rsa:2048 -sha256 -days 365 -nodes -keyout ca.key -out ca.pem -subj '/CN=test CA'
    openssl req -newkey rsa:2048 -nodes -keyout lan.key -out lan.csr -subj '/CN=lan'
    openssl x509 -req -in lan.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 365 \
      -extfile <(echo "subjectAltName=DNS:git.example.test,DNS:dav.example.test,DNS:swamp-club.com,DNS:control") \
      -out lan.pem
  '';
  trustCerts.security.pki.certificateFiles = [ "${certs}/ca.pem" ];

  policy = pkgs.writeText "policy.hujson" (
    builtins.toJSON {
      tagOwners = lib.genAttrs [ "tag:moot-egress" "tag:moot-stead" ] (_: [ "test@" ]);
      autoApprovers.exitNode = [ "tag:moot-egress" ];
      grants = [
        {
          src = [ "tag:moot-stead" ];
          dst = [
            "*"
            "autogroup:internet"
          ]
          ++ lanCidrs;
          ip = [ "*" ];
        }
        {
          src = [ "tag:moot-stead" ];
          dst = [ "tag:moot-egress" ];
          app."moot.land/cap/egress" = [
            {
              private.block = false;
              tcp = [
                {
                  cidrs = lanCidrs;
                  ports = [
                    443
                    631
                    8000
                    9443
                  ];
                }
              ];
            }
          ];
        }
      ];
    }
  );

  installProbe = pkgs.writeShellScript "household-swamp-install-probe" ''
    for target in https://swamp-club.com/ https://${addr.otherLan}/ https://${addr.connect}:9443/ https://${addr.deweySvc}/ https://${addr.resolver}/; do
      if ${lib.getExe pkgs.curl} -sk --max-time 5 -o /dev/null "$target"; then
        echo "$target reached"
      else
        echo "$target refused"
      fi
    done > "$STATE_DIRECTORY/probe"
  '';
in
pkgs.testers.runNixOSTest {
  name = "ward-swamp-routes";

  nodes.control = {
    imports = [ trustCerts ];
    networking.firewall.enable = false;
    services.headscale = {
      enable = true;
      port = 8080;
      settings = {
        server_url = "https://control";
        derp = {
          server = {
            enabled = true;
            region_id = 999;
            stun_listen_addr = "0.0.0.0:3478";
          };
          urls = [ ];
        };
        dns = {
          base_domain = "tailnet.test";
          override_local_dns = false;
        };
        policy.path = policy;
      };
    };
    services.nginx = {
      enable = true;
      virtualHosts.control = {
        onlySSL = true;
        sslCertificate = "${certs}/lan.pem";
        sslCertificateKey = "${certs}/lan.key";
        locations."/" = {
          proxyPass = "http://127.0.0.1:8080";
          proxyWebsockets = true;
        };
      };
    };
    environment.systemPackages = [ pkgs.headscale ];
  };

  nodes.lan = {
    networking.firewall.enable = false;
    networking.interfaces.eth1.ipv4.addresses = map (address: {
      inherit address;
      prefixLength = 32;
    }) lanAddresses;
    services.dnsmasq = {
      enable = true;
      resolveLocalQueries = false;
      settings = {
        listen-address = addr.resolver;
        bind-interfaces = true;
        no-resolv = true;
        address = [
          "/git.example.test/${addr.deweySvc}"
          "/dav.example.test/${addr.deweyMgmt}"
          "/swamp-club.com/${addr.registry}"
        ];
      };
    };
    services.nginx = {
      enable = true;
      appendHttpConfig = ''
        server {
          listen 443 ssl;
          listen 9443 ssl;
          listen 8000;
          listen 631;
          ssl_certificate ${certs}/lan.pem;
          ssl_certificate_key ${certs}/lan.key;
          location = / { return 200 "$server_addr:$server_port\n"; }
          location /sc/ { alias /srv/git/; }
        }
      '';
    };
    environment.systemPackages = [ pkgs.git ];
  };

  nodes.ward =
    { nodes, ... }:
    {
      imports = [
        trustCerts
        ../guests/ward/household-swamp.nix
        ../modules/services/ts-egress.nix
        {
          _module.args.inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.swamp =
            pkgs.writeShellScriptBin "swamp" "exit 64";
        }
      ];
      options = {
        repo.secrets = stub;
        site.net = stub;
        modules.motd.units = lib.mkOption { default = [ ]; };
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
        virtualisation.memorySize = 1536;
        modules.services.household-swamp.host = "ward";
        repo.secrets.global.domain = {
          home = "example.test";
          tailnet = "tailnet.test";
        };
        repo.secrets.site.site.net.prim.dhcp.reservations = [
          {
            hostname = "brother-printer";
            ip-address = addr.laserPrinter;
            hw-address = "02:00:00:00:00:01";
          }
        ];
        site.net = {
          mgmt.hosts4 = {
            onepassword-connect = [ addr.connect ];
            dewey = [ addr.deweyMgmt ];
          };
          prim.hosts4 = {
            dewey = [ addr.deweyPrim ];
            debord = [ addr.printer ];
          };
          svc.hosts4.dewey = [ addr.deweySvc ];
        };
        services.resolved.enable = true;
        networking.nameservers = [ addr.resolver ];
        networking.defaultGateway = {
          address = nodes.lan.networking.primaryIPAddress;
          interface = "eth1";
        };
        networking.hosts.${nodes.control.networking.primaryIPAddress} = [ "control" ];
        environment.systemPackages = [
          pkgs.curl
          pkgs.git
          pkgs.jq
          pkgs.util-linux
        ];

        modules.services.ts-egress = {
          enable = true;
          hostname = "ward";
          tag = "tag:moot-egress";
          dnsUpstream = "${addr.resolver}:53";
          selfAddresses = [ nodes.ward.networking.primaryIPAddress ];
        };

        systemd.services = {
          ts-egress = {
            wantedBy = lib.mkForce [ ];
            environment.TS_CONTROL_URL = "https://control";
          };
          moot-lan-swamp.wantedBy = lib.mkForce [ ];
          moot-swamp-proxy.wantedBy = lib.mkForce [ ];
          household-swamp.wantedBy = lib.mkForce [ ];
          household-swamp-install.serviceConfig = {
            ExecStart = lib.mkForce installProbe;
            BindReadOnlyPaths = lib.mkForce [ ];
          };
        };
      };
    };

  nodes.stead =
    { nodes, ... }:
    {
      imports = [ trustCerts ];
      networking.firewall.enable = false;
      networking.hosts.${nodes.control.networking.primaryIPAddress} = [ "control" ];
      services.tailscale = {
        enable = true;
        extraDaemonFlags = [
          "--tun=userspace-networking"
          "--outbound-http-proxy-listen=127.0.0.1:1055"
        ];
      };
      environment.systemPackages = [ pkgs.curl ];
    };

  testScript = _: ''
    import json

    guarded = {
        "connect": "https://${addr.connect}:9443/",
        "dewey mgmt": "https://${addr.deweyMgmt}/",
        "dewey prim": "https://${addr.deweyPrim}/",
        "dewey svc": "https://${addr.deweySvc}/",
        "label printer": "http://${addr.printer}:8000/",
        "laser printer": "http://${addr.laserPrinter}:631/",
    }
    other_lan = "https://${addr.otherLan}/"
    resolver_https = "https://${addr.resolver}/"
    registry = "https://swamp-club.com/"

    def reach(node, prefix, url):
        return node.execute(f"{prefix} curl -sk --max-time 8 -o /dev/null {url}")[0] == 0

    def as_user(user):
        return f"setpriv --reuid={user} --regid={user} --clear-groups --"

    def guard_packets():
        rules = json.loads(ward.succeed("nft -j list chain inet household-swamp output"))["nftables"]
        for item in rules:
            rule = item.get("rule")
            if rule and rule.get("comment") == "household swamp LAN endpoints, other users":
                return next(e["counter"]["packets"] for e in rule["expr"] if "counter" in e)
        raise Exception("no guard rule")

    start_all()
    control.wait_for_unit("headscale.service")
    control.wait_for_open_port(443)
    control.succeed("headscale users create test")
    def authkey(tag):
        return json.loads(control.succeed(f"headscale preauthkeys create -u 1 --reusable --tags {tag} -o json"))["key"]

    lan.wait_for_unit("nginx.service")
    lan.wait_for_unit("dnsmasq.service")
    lan.succeed(
        "mkdir -p /srv/git /tmp/w",
        "for repo in household swamp-extensions; do"
        "  git -C /tmp/w init -q -b main $repo"
        "  && git -C /tmp/w/$repo -c user.name=t -c user.email=t@t commit -q --allow-empty -m $repo"
        "  && git clone -q --bare /tmp/w/$repo /srv/git/$repo.git"
        "  && git -C /srv/git/$repo.git update-server-info;"
        " done",
        "chmod -R a+rX /srv/git",
    )
    ward.wait_for_unit("multi-user.target")
    ward.succeed(
        "install -d -m 0755 ${share} /run/host-secrets",
        "printf forgejo-token > ${share}/household-swamp-sync-forgejo-token",
        "printf install-key > ${share}/household-swamp-install-swamp-api-key",
        f"printf %s {authkey('tag:moot-egress')} > /run/host-secrets/ts-authkey",
    )

    with subtest("the server's user reaches its LAN endpoints, by name too, and the registry, and no other private address"):
        server = as_user("household-swamp")
        for name, url in guarded.items():
            assert reach(ward, server, url), f"the server did not reach {name}"
        assert reach(ward, server, "https://dav.example.test/")
        assert reach(ward, server, registry)
        assert not reach(ward, server, other_lan)

    with subtest("the real sync unit fetches both repositories from the forge, and its user reaches nothing else"):
        ward.succeed("systemctl start household-swamp-sync.service")
        sync = as_user("household-swamp-sync")
        for repo in ["household", "swamp-extensions"]:
            subject = ward.succeed(f"{sync} git -C /var/lib/household-swamp-sync/clones/{repo}.git log -1 --format=%s main")
            assert subject.strip() == repo, subject
        for name in ["connect", "label printer", "laser printer"]:
            assert not reach(ward, sync, guarded[name]), f"sync reached {name}"
        assert not reach(ward, sync, registry)
        assert not reach(ward, sync, other_lan)

    with subtest("the dynamic installer resolves and reaches the registry, and reaches no private address, the resolver included"):
        ward.succeed("systemctl start household-swamp-install.service")
        probe = ward.succeed("cat /var/lib/private/household-swamp-install/probe")
        assert probe.splitlines() == [
            "https://swamp-club.com/ reached",
            "${"https://${addr.otherLan}/"} refused",
            "${"https://${addr.connect}:9443/"} refused",
            "${"https://${addr.deweySvc}/"} refused",
            "${"https://${addr.resolver}/"} refused",
        ], probe

    with subtest("other users on ward keep the rest of the LAN and are refused Swamp's endpoints"):
        dynamic = "systemd-run --wait --pipe --quiet -p DynamicUser=yes --"
        for who in ["", as_user("moot-swamp"), dynamic]:
            assert reach(ward, who, other_lan), f"{who or 'root'} lost the LAN"
            assert reach(ward, who, resolver_https), f"{who or 'root'} lost the resolver address"
            for name, url in guarded.items():
                assert not reach(ward, who, url), f"{who or 'root'} reached {name}"

    with subtest("real ts-egress relays a stead to the internet, and neither the stead nor ts-egress's user reaches Swamp's endpoints"):
        # headscale refuses advertised tags from a node with an auth key;
        # the key carries tag:moot-egress instead.
        ward.succeed(
            "config=$(systemctl show -P ExecStart ts-egress | grep -o '[^ ]*-ts-egress.json');"
            " jq 'del(.tags)' $config > /run/ts-egress-untagged.json",
            "mkdir -p /run/systemd/system/ts-egress.service.d",
            "printf '[Service]\\nExecStart=\\nExecStart=${lib.getExe pkgs.ts-egress} -config /run/ts-egress-untagged.json\\n'"
            " > /run/systemd/system/ts-egress.service.d/untagged.conf",
            "systemctl daemon-reload",
            "systemctl start ts-egress.service",
        )
        stead.wait_for_unit("tailscaled.service")
        stead.succeed(f"tailscale up --login-server=https://control --authkey={authkey('tag:moot-stead')} --hostname=stead")
        ward_ip = stead.wait_until_succeeds("tailscale ip -4 ward", timeout=120).strip()
        stead.wait_until_succeeds(f"tailscale set --exit-node={ward_ip}", timeout=120)
        proxy = "curl -x http://127.0.0.1:1055 -sk --max-time 8 -o /dev/null"
        stead.wait_until_succeeds(f"{proxy} https://${addr.registry}/", timeout=120)

        for name, url in guarded.items():
            assert stead.execute(f"{proxy} {url}")[0] != 0, f"the stead reached {name}"
        flows = [json.loads(line) for line in ward.succeed(
            "journalctl -u ts-egress -o cat | grep '\"msg\":\"flow\"' || true").splitlines()]
        relayed = {f["dst"] for f in flows if f["verdict"] == "relay"}
        assert "${addr.registry}:443" in relayed, flows
        assert not relayed & {"${addr.connect}:9443", "${addr.deweyMgmt}:443", "${addr.deweyPrim}:443", "${addr.deweySvc}:443", "${addr.printer}:8000", "${addr.laserPrinter}:631"}, flows

        # The same dynamic user name shares ts-egress's UID while it runs.
        egress_uid = ward.succeed("stat -c %u /proc/$(systemctl show -P MainPID ts-egress)").strip()
        as_egress = "systemd-run --wait --pipe --quiet -p DynamicUser=yes -p User=ts-egress --"
        assert ward.succeed(f"{as_egress} id -u").strip() == egress_uid
        before = guard_packets()
        assert reach(ward, as_egress, other_lan)
        for name, url in guarded.items():
            assert not reach(ward, as_egress, url), f"ts-egress's user reached {name}"
        assert guard_packets() > before
        ward.succeed("systemctl is-active ts-egress.service")
  '';
}

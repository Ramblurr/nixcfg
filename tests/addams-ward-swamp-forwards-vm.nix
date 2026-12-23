{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  siteLib =
    (import inputs.nixpkgs {
      inherit (pkgs.stdenv.hostPlatform) system;
      overlays = [ (import ../lib inputs) ];
    }).lib;

  fixtureSecrets = {
    global = (import ./fixtures/moot-wright/global.nix) // {
      email = {
        home = "admin@example.test";
        siteRelay = "10.5.0.3";
      };
    };
    site = import ./fixtures/household-swamp/site.nix;
    local.wan0.iface = "wan0";
  };

  addamsBase = {
    imports = [
      inputs.nixos-nftables-firewall.nixosModules.default
      ../config/site.nix
      ../hosts/addams/modules/firewall
    ];
    options.repo = {
      secretFiles = lib.mkOption {
        type = lib.types.attrsOf lib.types.path;
        default = { };
      };
      secrets = lib.mkOption {
        type = lib.types.attrs;
        default = { };
      };
    };
    config = {
      networking.hostName = "addams";
      repo.secrets = fixtureSecrets;
      inherit (fixtureSecrets.site) site;
    };
  };

  prodAddams = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    specialArgs.lib = siteLib;
    modules = [ addamsBase ];
  };

  prodRuleset = pkgs.writeText "addams-prod-ruleset.nft" prodAddams.config.networking.nftables.ruleset;

  wardCfg =
    (inputs.self.lib.nixcfg.mkGuest "ward" {
      extraModules = [
        {
          modules.services.household-swamp.host = lib.mkForce "ward";
          repo.secretFiles = {
            global = lib.mkForce ./fixtures/moot-wright/global.nix;
            site = lib.mkForce ./fixtures/household-swamp/site.nix;
            local = lib.mkForce ./fixtures/immich/local.nix;
          };
        }
      ];
    }).config;

  wardRoutedPairs = pkgs.writeText "ward-routed-pairs.json" (
    builtins.toJSON (
      lib.sort (a: b: "${a.address}:${toString a.port}" < "${b.address}:${toString b.port}") (
        builtins.filter (
          endpoint: endpoint.address != lib.head wardCfg.site.net.svc.hosts4.dewey
        ) wardCfg.modules.services.household-swamp.lan.server
      )
    )
  );

  echoServer = pkgs.writeText "echo-server.py" ''
    import json
    import socket
    import sys
    import threading


    def serve_tcp(addr, port):
        srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        srv.bind((addr, port))
        srv.listen(32)
        while True:
            conn, peer = srv.accept()
            with conn:
                local = conn.getsockname()
                payload = json.dumps({"proto": "tcp", "src": peer[0], "dst": local[0], "port": local[1]}) + "\n"
                conn.sendall(payload.encode())


    def serve_udp(addr, port):
        srv = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        srv.bind((addr, port))
        while True:
            data, peer = srv.recvfrom(2048)
            payload = json.dumps({"proto": "udp", "src": peer[0], "dst": addr, "port": port, "len": len(data)}) + "\n"
            srv.sendto(payload.encode(), peer)


    threads = []
    for spec in sys.argv[1:]:
        proto, addr, port_s = spec.split(":")
        port = int(port_s)
        fn = serve_tcp if proto == "tcp" else serve_udp
        t = threading.Thread(target=fn, args=(addr, port), daemon=True)
        t.start()
        threads.append(t)

    for t in threads:
        t.join()
  '';

  probeClient = pkgs.writeText "probe-client.py" ''
    import socket
    import sys

    proto, src, dst, port_s = sys.argv[1:5]
    port = int(port_s)
    if proto == "tcp":
        s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        s.settimeout(2.5)
        s.bind((src, 0))
        s.connect((dst, port))
        data = s.recv(4096)
        s.close()
        if not data:
            sys.exit(2)
        sys.stdout.write(data.decode())
    elif proto == "udp":
        s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        s.settimeout(2.0)
        s.bind((src, 0))
        s.connect((dst, port))
        s.send(b"ping")
        data = s.recv(4096)
        s.close()
        sys.stdout.write(data.decode())
    else:
        sys.exit(3)
  '';

  targetListeners =
    let
      primAddrs = [
        "10.9.4.17"
        "10.9.4.21"
        "10.9.5.1"
        "10.9.4.25"
      ];
      mgmtAddrs = [
        "10.9.8.14"
        "10.9.8.22"
        "10.9.8.21"
      ];
      ports = [
        443
        631
        8000
        9443
      ];
      tcpSpecs = lib.concatMap (addr: map (port: "tcp:${addr}:${toString port}") ports) (
        primAddrs ++ mgmtAddrs
      );
      udpSpecs = [
        "udp:10.9.4.17:443"
        "udp:10.9.4.21:8000"
        "udp:10.9.5.1:631"
        "udp:10.9.8.14:443"
        "udp:10.9.8.22:9443"
      ];
    in
    lib.concatStringsSep " " (tcpSpecs ++ udpSpecs);
in
pkgs.testers.runNixOSTest {
  name = "addams-ward-swamp-forwards";
  node.specialArgs.lib = siteLib;

  nodes = {
    addams = {
      imports = [ addamsBase ];
      virtualisation.vlans = [
        1
        2
        3
      ];
      networking.useDHCP = false;
      networking.interfaces = lib.mkForce { };
      networking.nftables.firewall.rules.temporary_allow_inter_vlan.enable = false;
      services.timesyncd.enable = lib.mkForce false;
      systemd.network = {
        enable = true;
        links = {
          "10-svc" = {
            matchConfig.OriginalName = "eth1";
            linkConfig.Name = "svc";
          };
          "10-prim" = {
            matchConfig.OriginalName = "eth2";
            linkConfig.Name = "prim";
          };
          "10-mgmt" = {
            matchConfig.OriginalName = "eth3";
            linkConfig.Name = "mgmt";
          };
        };
        networks = {
          "30-svc" = {
            matchConfig.Name = "svc";
            address = [ "172.20.20.1/24" ];
          };
          "30-prim" = {
            matchConfig.Name = "prim";
            address = [ "10.9.4.1/22" ];
          };
          "30-mgmt" = {
            matchConfig.Name = "mgmt";
            address = [ "10.9.8.1/23" ];
          };
        };
      };
      services.dnsmasq = {
        enable = true;
        resolveLocalQueries = false;
        settings = {
          listen-address = "172.20.20.1";
          bind-interfaces = true;
          no-resolv = true;
          address = [
            "/git.example.test/10.9.4.17"
            "/clients.work.test/10.9.4.17"
          ];
        };
      };
      systemd.services.router-probe-listener = {
        wantedBy = [ "multi-user.target" ];
        after = [ "network-online.target" ];
        wants = [ "network-online.target" ];
        serviceConfig.ExecStart = "${lib.getExe pkgs.python3} ${echoServer} tcp:172.20.20.1:443 tcp:10.9.4.1:443";
      };
      environment.systemPackages = [
        pkgs.nftables
        pkgs.python3
      ];
    };

    ward = {
      virtualisation.vlans = [ 1 ];
      networking.useDHCP = false;
      networking.firewall.enable = false;
      networking.interfaces = lib.mkForce { };
      services.timesyncd.enable = lib.mkForce false;
      systemd.network = {
        enable = true;
        networks."30-eth1" = {
          matchConfig.Name = "eth1";
          address = [
            "172.20.20.27/24"
            "172.20.20.99/24"
          ];
          routes = [
            {
              Gateway = "172.20.20.1";
            }
          ];
        };
      };
      systemd.services.ward-reverse-listener = {
        wantedBy = [ "multi-user.target" ];
        after = [ "network-online.target" ];
        wants = [ "network-online.target" ];
        serviceConfig.ExecStart = "${lib.getExe pkgs.python3} ${echoServer} tcp:172.20.20.27:443 tcp:172.20.20.27:8000";
      };
      environment.systemPackages = [
        pkgs.dig
        pkgs.python3
      ];
    };

    svcpeer = {
      virtualisation.vlans = [ 1 ];
      networking.useDHCP = false;
      networking.firewall.enable = false;
      networking.interfaces = lib.mkForce { };
      services.timesyncd.enable = lib.mkForce false;
      systemd.network = {
        enable = true;
        networks."30-eth1" = {
          matchConfig.Name = "eth1";
          address = [ "172.20.20.3/24" ];
          routes = [
            {
              Gateway = "172.20.20.1";
            }
          ];
        };
      };
      systemd.services.svcpeer-listener = {
        wantedBy = [ "multi-user.target" ];
        after = [ "network-online.target" ];
        wants = [ "network-online.target" ];
        serviceConfig.ExecStart = "${lib.getExe pkgs.python3} ${echoServer} tcp:172.20.20.3:443";
      };
      environment.systemPackages = [ pkgs.python3 ];
    };

    targets = {
      virtualisation.vlans = [
        2
        3
      ];
      networking.useDHCP = false;
      networking.firewall.enable = false;
      networking.interfaces = lib.mkForce { };
      services.timesyncd.enable = lib.mkForce false;
      boot.kernel.sysctl = {
        "net.ipv4.conf.all.rp_filter" = 2;
        "net.ipv4.conf.default.rp_filter" = 2;
      };
      systemd.network = {
        enable = true;
        networks = {
          "30-prim" = {
            matchConfig.Name = "eth1";
            address = [
              "10.9.4.17/22"
              "10.9.4.21/22"
              "10.9.5.1/22"
              "10.9.4.25/22"
            ];
            routes = [
              {
                Gateway = "10.9.4.1";
                Table = 1004;
              }
            ];
            routingPolicyRules = [
              {
                From = "10.9.4.0/22";
                Table = 1004;
                Priority = 32000;
              }
            ];
          };
          "30-mgmt" = {
            matchConfig.Name = "eth2";
            address = [
              "10.9.8.14/23"
              "10.9.8.22/23"
              "10.9.8.21/23"
            ];
            routes = [
              {
                Gateway = "10.9.8.1";
                Table = 1009;
              }
            ];
            routingPolicyRules = [
              {
                From = "10.9.8.0/23";
                Table = 1009;
                Priority = 32000;
              }
            ];
          };
        };
      };
      systemd.services.target-listeners = {
        wantedBy = [ "multi-user.target" ];
        after = [ "network-online.target" ];
        wants = [ "network-online.target" ];
        serviceConfig.ExecStart = "${lib.getExe pkgs.python3} ${echoServer} ${targetListeners}";
      };
      environment.systemPackages = [ pkgs.python3 ];
    };
  };

  testScript = ''
    import json

    ward_ip = "172.20.20.27"
    other_svc_ip = "172.20.20.99"

    allowed = [
        ("rule-ward_household_swamp_prim", "allow ward household-swamp to dewey prim HTTPS", "10.9.4.17", 443),
        ("rule-ward_household_swamp_prim", "allow ward household-swamp to debord label-printer", "10.9.4.21", 8000),
        ("rule-ward_household_swamp_prim", "allow ward household-swamp to brother laser printer IPP", "10.9.5.1", 631),
        ("rule-ward_household_swamp_mgmt", "allow ward household-swamp to dewey mgmt HTTPS", "10.9.8.14", 443),
        ("rule-ward_household_swamp_mgmt", "allow ward household-swamp to 1Password Connect TLS", "10.9.8.22", 9443),
    ]

    cross_products = [
        ("10.9.4.21", 443),
        ("10.9.4.21", 631),
        ("10.9.4.21", 9443),
        ("10.9.4.17", 8000),
        ("10.9.4.17", 631),
        ("10.9.4.17", 9443),
        ("10.9.5.1", 443),
        ("10.9.5.1", 8000),
        ("10.9.5.1", 9443),
        ("10.9.8.14", 8000),
        ("10.9.8.14", 631),
        ("10.9.8.14", 9443),
        ("10.9.8.22", 443),
        ("10.9.8.22", 8000),
        ("10.9.8.22", 631),
        ("10.9.8.21", 443),
        ("10.9.8.21", 8000),
        ("10.9.4.25", 443),
    ]

    def probe(node, proto, src, dst, port):
        rc, out = node.execute(f"python3 ${probeClient} {proto} {src} {dst} {port}")
        return rc, out.strip()

    def rule_counters():
        counts = {}
        for chain in ("rule-ward_household_swamp_prim", "rule-ward_household_swamp_mgmt"):
            rc, out = addams.execute(f"nft -j list chain inet firewall {chain}")
            if rc != 0:
                continue
            data = json.loads(out)["nftables"]
            for item in data:
                rule = item.get("rule")
                if rule and rule.get("comment"):
                    packets = next(e["counter"]["packets"] for e in rule["expr"] if "counter" in e)
                    counts[(chain, rule["comment"])] = packets
        return counts

    def drop_packets(chain_name, comment):
        data = json.loads(addams.succeed(f"nft -j list chain inet firewall {chain_name}"))["nftables"]
        for item in data:
            rule = item.get("rule")
            if rule and rule.get("comment") == comment:
                return next(e["counter"]["packets"] for e in rule["expr"] if "counter" in e)
        raise Exception(f"missing drop rule {comment} in {chain_name}")

    start_all()
    for m in (addams, ward, svcpeer, targets):
        m.wait_for_unit("multi-user.target")

    addams.wait_for_unit("nftables.service")
    addams.wait_for_unit("dnsmasq.service")
    addams.wait_for_unit("router-probe-listener.service")
    ward.wait_for_unit("ward-reverse-listener.service")
    svcpeer.wait_for_unit("svcpeer-listener.service")
    targets.wait_for_unit("target-listeners.service")

    addams.wait_until_succeeds("ping -c1 -W1 172.20.20.27")
    addams.wait_until_succeeds("ping -c1 -W1 172.20.20.3")
    addams.wait_until_succeeds("ping -c1 -W1 10.9.4.17")
    addams.wait_until_succeeds("ping -c1 -W1 10.9.8.14")

    with subtest("broad inter-vlan allow is excluded and listeners are live"):
        ruleset = addams.succeed("nft list ruleset")
        assert "temporary_allow_inter_vlan" not in ruleset, ruleset
        for addr, port in [("10.9.4.17", 443), ("10.9.4.21", 8000), ("10.9.5.1", 631), ("10.9.8.14", 443), ("10.9.8.22", 9443)]:
            rc, out = probe(targets, "udp", addr, addr, port)
            assert rc == 0, f"local udp listener failed for {addr}:{port}: {out}"
            rc, out = probe(targets, "tcp", addr, addr, port)
            assert rc == 0, f"local tcp listener failed for {addr}:{port}: {out}"
        for port in (443, 8000):
            rc, out = probe(ward, "tcp", ward_ip, ward_ip, port)
            assert rc == 0, f"ward reverse listener failed on {port}: {out}"
        for addr in ("172.20.20.1", "10.9.4.1"):
            rc, out = probe(addams, "tcp", addr, addr, 443)
            assert rc == 0, f"router listener failed on {addr}:443: {out}"

    with subtest("each of the five routed ward TCP pairs succeeds with exact source, destination, reply, and per-destination counter"):
        before = rule_counters()
        failures = []
        for chain, comment, dst, port in allowed:
            prev = rule_counters()
            rc, out = probe(ward, "tcp", ward_ip, dst, port)
            if rc != 0:
                failures.append(f"ward -> {dst}:{port} failed (rc={rc}): {out}")
                continue
            reply = json.loads(out)
            if reply != {"proto": "tcp", "src": ward_ip, "dst": dst, "port": port}:
                failures.append(f"ward -> {dst}:{port} unexpected reply: {reply}")
                continue
            after = rule_counters()
            expected = dict(prev)
            if (chain, comment) not in expected:
                failures.append(f"missing explicit counter rule {(chain, comment)} after {dst}:{port}")
                continue
            expected[(chain, comment)] += 1
            if after != expected:
                failures.append(f"counter mismatch after {dst}:{port}: got {after}, want {expected}")
        assert not failures, "\n".join(failures)
        assert set(before.keys()) == {(c, m) for c, m, _, _ in allowed}, before
        assert all(v == 0 for v in before.values()), before

    with subtest("production ruleset keeps temporary_allow_inter_vlan after explicit ward rules and does not touch input or reverse chains"):
        ward_routed = json.load(open("${wardRoutedPairs}"))
        tested_routed = sorted(
            [{"address": dst, "port": port} for _, _, dst, port in allowed],
            key=lambda e: f"{e['address']}:{e['port']}",
        )
        assert ward_routed == tested_routed, f"ward routed set {ward_routed} != addams allowed {tested_routed}"

        prod = open("${prodRuleset}").read()

        def chain_body(text, name):
            marker = f"chain {name} {{"
            assert marker in text, f"missing {marker}"
            body = text.split(marker, 1)[1].split("}", 1)[0]
            return body

        svc_prim = chain_body(prod, "traverse-from-svc-zone-to-prim-zone-rule")
        assert "jump rule-ward_household_swamp_prim" in svc_prim, svc_prim
        assert "temporary_allow_inter_vlan" in svc_prim, svc_prim
        assert svc_prim.index("jump rule-ward_household_swamp_prim") < svc_prim.index("temporary_allow_inter_vlan"), svc_prim

        svc_mgmt = chain_body(prod, "traverse-from-svc-zone-to-mgmt-zone-rule")
        assert "jump rule-ward_household_swamp_mgmt" in svc_mgmt, svc_mgmt
        assert "temporary_allow_inter_vlan" in svc_mgmt, svc_mgmt
        assert svc_mgmt.index("jump rule-ward_household_swamp_mgmt") < svc_mgmt.index("temporary_allow_inter_vlan"), svc_mgmt

        for forbidden_chain in (
            "traverse-from-svc-zone-to-fw-zone-rule",
            "traverse-from-prim-zone-to-svc-zone-rule",
            "traverse-from-mgmt-zone-to-svc-zone-rule",
        ):
            body = chain_body(prod, forbidden_chain)
            assert "ward_household_swamp" not in body, f"unexpected ward rule in {forbidden_chain}: {body}"

    with subtest("on-link svc peer and router UDP/TCP DNS succeed without touching LAN forward counters"):
        before = rule_counters()
        rc, out = probe(ward, "tcp", ward_ip, "172.20.20.3", 443)
        assert rc == 0, f"on-link dewey svc failed: {out}"
        assert json.loads(out) == {"proto": "tcp", "src": ward_ip, "dst": "172.20.20.3", "port": 443}, out

        udp_dns = ward.succeed(f"dig +short +time=2 +tries=1 -b {ward_ip} @172.20.20.1 git.example.test").strip()
        assert udp_dns == "10.9.4.17", udp_dns
        tcp_dns = ward.succeed(f"dig +tcp +short +time=2 +tries=1 -b {ward_ip} @172.20.20.1 clients.work.test").strip()
        assert tcp_dns == "10.9.4.17", tcp_dns

        assert rule_counters() == before

    with subtest("another svc source is denied all five routed pairs"):
        before_rules = rule_counters()
        before_drops = drop_packets("forward", "Default drop rule for forward chain")
        for _, _, dst, port in allowed:
            rc, out = probe(ward, "tcp", other_svc_ip, dst, port)
            assert rc != 0, f"other svc source unexpectedly reached {dst}:{port}: {out}"
        assert drop_packets("forward", "Default drop rule for forward chain") >= before_drops + len(allowed)
        assert rule_counters() == before_rules

    with subtest("ward is denied cross-products and unrelated hosts"):
        before_rules = rule_counters()
        before_drops = drop_packets("forward", "Default drop rule for forward chain")
        for dst, port in cross_products:
            rc, out = probe(ward, "tcp", ward_ip, dst, port)
            assert rc != 0, f"ward unexpectedly reached {dst}:{port}: {out}"
        assert drop_packets("forward", "Default drop rule for forward chain") >= before_drops + len(cross_products)
        assert rule_counters() == before_rules

    with subtest("ward is denied UDP to all five allowed destination/port pairs"):
        before_rules = rule_counters()
        before_drops = drop_packets("forward", "Default drop rule for forward chain")
        for _, _, dst, port in allowed:
            rc, out = probe(ward, "udp", ward_ip, dst, port)
            assert rc != 0, f"ward UDP unexpectedly reached {dst}:{port}: {out}"
        assert drop_packets("forward", "Default drop rule for forward chain") >= before_drops + len(allowed)
        assert rule_counters() == before_rules

    with subtest("unsolicited reverse TCP connections from prim and mgmt to ward are denied"):
        before_rules = rule_counters()
        before_drops = drop_packets("forward", "Default drop rule for forward chain")
        reverse_sources = ["10.9.4.17", "10.9.4.21", "10.9.5.1", "10.9.8.14", "10.9.8.22"]
        for src in reverse_sources:
            for port in (443, 8000):
                rc, out = probe(targets, "tcp", src, ward_ip, port)
                assert rc != 0, f"reverse {src} -> {ward_ip}:{port} unexpectedly succeeded: {out}"
        assert drop_packets("forward", "Default drop rule for forward chain") >= before_drops + len(reverse_sources) * 2
        assert rule_counters() == before_rules

    with subtest("ward is denied router INPUT on port 443"):
        before_rules = rule_counters()
        before_drops = drop_packets("input", "Default drop rule for input chain")
        for dst in ("172.20.20.1", "10.9.4.1"):
            rc, out = probe(ward, "tcp", ward_ip, dst, 443)
            assert rc != 0, f"ward unexpectedly reached router INPUT {dst}:443: {out}"
        assert drop_packets("input", "Default drop rule for input chain") >= before_drops + 2
        assert rule_counters() == before_rules

    with subtest("removing any one explicit tuple denies only that tuple"):
        for chain, comment, dst, port in allowed:
            data = json.loads(addams.succeed(f"nft -j -a list chain inet firewall {chain}"))["nftables"]
            handle = next(
                item["rule"]["handle"]
                for item in data
                if item.get("rule") and item["rule"].get("comment") == comment
            )
            addams.succeed(f"nft delete rule inet firewall {chain} handle {handle}")
            rc, out = probe(ward, "tcp", ward_ip, dst, port)
            assert rc != 0, f"removing {comment} still allowed {dst}:{port}: {out}"
            for _, _, other_dst, other_port in allowed:
                if (other_dst, other_port) == (dst, port):
                    continue
                rc, out = probe(ward, "tcp", ward_ip, other_dst, other_port)
                assert rc == 0, f"removing {comment} broke unrelated {other_dst}:{other_port}: {out}"
            addams.succeed("systemctl restart nftables.service")
  '';
}

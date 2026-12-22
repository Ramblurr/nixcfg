{ inputs, pkgs }:
let
  inherit (pkgs) lib;

  homesteadNode = {
    tap = {
      id = "mw-homestead";
      hostAddress = "10.77.0.1";
      guestAddress = "10.77.0.2";
    };
    uplink = {
      id = "mn-homestead";
      hostAddress = "172.31.255.1";
      nodeAddress = "172.31.255.2";
    };
    authKeyFile = "/run/keys/homestead-ts-authkey";
    dnsResolver = "198.51.100.53";
    members = {
      casey = {
        hostname = "wright-casey";
        authKeyFile = "/run/keys/homestead-casey-ts-authkey";
        proxyPort = 1057;
        t3Port = 3781;
        ingressPort = 3881;
      };
      viki = {
        hostname = "wright-viki";
        authKeyFile = "/run/keys/homestead-viki-ts-authkey";
        proxyPort = 1058;
        t3Port = 3782;
        ingressPort = 3882;
      };
    };
  };

  worksteadNode = {
    tap = {
      id = "mw-workstead";
      hostAddress = "10.77.0.1";
      guestAddress = "10.77.0.2";
    };
    uplink = {
      id = "mn-workstead";
      hostAddress = "172.31.255.5";
      nodeAddress = "172.31.255.6";
    };
    authKeyFile = "/run/keys/workstead-ts-authkey";
    dnsResolver = "198.51.100.53";
  };

  anvilNode = {
    tap = {
      id = "mw-anvil";
      hostAddress = "10.77.0.1";
      guestAddress = "10.77.0.2";
    };
    uplink = {
      id = "mn-anvil";
      hostAddress = "172.31.255.9";
      nodeAddress = "172.31.255.10";
    };
    authKeyFile = "/run/keys/anvil-ts-authkey";
    dnsResolver = "198.51.100.53";
    builder = {
      allowTags = [ "tag:moot-workstead" ];
      hostKeyFile = "/run/keys/anvil-ssh-host-key";
    };
  };

  viewerConfig = {
    homestead = {
      casey = {
        port = 3981;
        authKey = "op://thingstead/thingstead-bootstrap/homestead-casey-browser-authkey";
      };
      viki = {
        port = 3982;
        authKey = "op://thingstead/thingstead-bootstrap/homestead-viki-browser-authkey";
      };
    };
  };

  evalHost =
    {
      nodes ? {
        homestead = homesteadNode;
        workstead = worksteadNode;
      },
      viewers ? { },
      onePasswordEnable ? true,
      guests ? { },
      extraModules ? [ ],
    }:
    (inputs.nixpkgs.lib.nixosSystem {
      inherit (pkgs.stdenv.hostPlatform) system;
      specialArgs = {
        inherit inputs;
        nodes = lib.mapAttrs (_: guestCfg: { config = guestCfg; }) guests;
      };
      modules = [
        { nixpkgs.pkgs = pkgs; }
        inputs.microvm.nixosModules.host
        inputs.impermanence.nixosModules.impermanence
        ../modules/motd.nix
        ../modules/microvm-host
        ../modules/services/onepassword-systemd-credentials.nix
        {
          networking.hostName = "thingstead-test";
          system.stateVersion = "26.05";
          fileSystems."/" = {
            device = "/dev/null";
            fsType = "ext4";
          };
          boot.loader.grub.enable = false;
          modules.services.onepassword-systemd-credentials = {
            enable = onePasswordEnable;
            connectHosts = [ "https://127.0.0.1:8443" ];
            bootstrapTokenFile = "/run/op-bootstrap-token";
          };
          modules.microvm-host = {
            enable = true;
            baseZfsDataset = "rpool/test";
            mootNodeUplinks = [ "eth1" ];
            mootNodes = nodes;
            mootViewers = viewers;
            selfDeployedGuests = builtins.attrNames guests;
          };
        }
      ]
      ++ extraModules;
    }).config;

  failuresOf =
    args:
    let
      c = evalHost args;
    in
    map (a: a.message) (lib.filter (a: !a.assertion) c.assertions);

  defaultHost = evalHost { };
  enabledHost = evalHost { viewers = viewerConfig; };
  taggedHost = evalHost {
    viewers.homestead.casey = viewerConfig.homestead.casey // {
      advertiseTags = [ "tag:wright-casey-browser" ];
    };
  };

  evalAssertions =
    assert failuresOf { } == [ ];
    assert !(defaultHost.systemd.services ? "moot-viewer@");
    assert !(defaultHost.systemd.services ? "moot-viewer-firewall@");
    assert !(defaultHost.users.users ? "moot-viewer-homestead-casey");
    assert !(defaultHost.environment.etc ? "moot-viewers/homestead-casey.env");
    assert
      !(builtins.any (
        d: (d.directory or d) == "/var/lib/moot-viewers"
      ) defaultHost.environment.persistence."/persist".directories);
    assert defaultHost.modules.services.onepassword-systemd-credentials.consumers == { };

    assert failuresOf { viewers = viewerConfig; } == [ ];
    assert
      failuresOf {
        viewers.homestead.casey = viewerConfig.homestead.casey // {
          advertiseTags = [ "tag:wright-casey-browser" ];
        };
      } == [ ];
    assert enabledHost.systemd.services ? "moot-viewer@";
    assert enabledHost.systemd.services ? "moot-viewer-firewall@";
    assert builtins.elem "moot-viewer-firewall@homestead.service"
      enabledHost.systemd.services."microvm@homestead".wants;
    assert builtins.elem "moot-viewer@homestead-casey.service"
      enabledHost.systemd.services."microvm@homestead".wants;
    assert builtins.elem "moot-viewer@homestead-viki.service"
      enabledHost.systemd.services."microvm@homestead".wants;
    assert
      !(builtins.elem "moot-viewer-firewall@workstead.service"
        enabledHost.systemd.services."microvm@workstead".wants
      );
    assert !(enabledHost.environment.etc ? "moot-viewers/workstead.firewall.env");
    assert
      enabledHost.systemd.services."moot-node@".serviceConfig.ExecStart
      == defaultHost.systemd.services."moot-node@".serviceConfig.ExecStart;
    assert
      enabledHost.systemd.services."moot-node-netns@".serviceConfig.ExecStart
      == defaultHost.systemd.services."moot-node-netns@".serviceConfig.ExecStart;
    assert
      enabledHost.modules.services.onepassword-systemd-credentials.consumers."moot-viewer@homestead-casey".ts-authkey
      == viewerConfig.homestead.casey.authKey;
    assert
      enabledHost.modules.services.onepassword-systemd-credentials.consumers."moot-viewer@homestead-viki".ts-authkey
      == viewerConfig.homestead.viki.authKey;
    assert builtins.any (
      d: (d.directory or d) == "/var/lib/moot-viewers"
    ) enabledHost.environment.persistence."/persist".directories;
    assert lib.hasInfix "nameserver 198.51.100.53"
      enabledHost.environment.etc."moot-viewers/homestead-casey.resolv.conf".text;
    assert lib.hasInfix "MOOT_VIEWER_ADVERTISE_TAGS=tag:wright-casey-browser"
      taggedHost.environment.etc."moot-viewers/homestead-casey.env".text;

    assert lib.any (lib.hasInfix "no modules.microvm-host.mootNodes record") (failuresOf {
      viewers.ghost.casey = {
        port = 3981;
        authKey = "/run/keys/ghost-casey-viewer";
      };
    });
    assert lib.any (lib.hasInfix "cannot attach a browser viewer to builder node") (failuresOf {
      nodes = {
        homestead = homesteadNode;
        anvil = anvilNode;
      };
      viewers.anvil.casey = {
        port = 3981;
        authKey = "/run/keys/anvil-casey-viewer";
      };
    });
    assert lib.any
      (lib.hasInfix "member not configured in modules.microvm-host.mootNodes.homestead.members")
      (failuresOf {
        viewers.homestead.stranger = {
          port = 3983;
          authKey = "/run/keys/stranger-viewer";
        };
      });

    assert lib.any (lib.hasInfix "shares viewer ports: 3981") (failuresOf {
      viewers.homestead = {
        casey = {
          port = 3981;
          authKey = "/run/keys/viewer-casey";
        };
        viki = {
          port = 3981;
          authKey = "/run/keys/viewer-viki";
        };
      };
    });
    assert lib.any (lib.hasInfix "clashes with an existing Moot port") (failuresOf {
      viewers.homestead.casey = {
        port = 3881;
        authKey = "/run/keys/viewer-casey";
      };
    });
    assert lib.any (lib.hasInfix "clashes with an existing Moot port") (failuresOf {
      viewers.homestead.casey = {
        port = 1057;
        authKey = "/run/keys/viewer-casey";
      };
    });
    assert lib.any (lib.hasInfix "disagrees with guest viewerPort") (failuresOf {
      viewers.homestead.casey = {
        port = 3981;
        authKey = "/run/keys/viewer-casey";
      };
      guests.homestead = {
        microvm = {
          interfaces = [ ];
          declaredRunner = {
            registerWithMachined = false;
            supportsNotifySocket = false;
          };
        };
        modules.microvm-guest = {
          mootVm = {
            enable = true;
            network = {
              tapId = "mw-homestead";
              hostAddress = "10.77.0.1";
              guestAddress = "10.77.0.2";
              prefixLength = 30;
              dnsResolver = "198.51.100.53";
              proxyPort = 1056;
            };
          };
          mootWright = {
            enable = true;
            t3Port = 3780;
            members = [
              {
                id = "casey";
                proxyPort = 1057;
                t3Port = 3781;
                splitterPort = 3881;
                phone = true;
                viewerPort = 3999;
              }
              {
                id = "viki";
                proxyPort = 1058;
                t3Port = 3782;
                splitterPort = 3882;
                phone = true;
              }
            ];
          };
        };
      };
    });

    assert lib.any (lib.hasInfix "must end with -browser") (failuresOf {
      viewers.homestead.casey = {
        hostname = "wright-casey";
        port = 3981;
        authKey = "/run/keys/viewer-casey";
      };
    });
    assert lib.any (lib.hasInfix "must be wright-casey-browser") (failuresOf {
      viewers.homestead.casey = {
        hostname = "other-browser";
        port = 3981;
        authKey = "/run/keys/viewer-casey";
      };
    });

    assert lib.all
      (
        badTag:
        lib.any (lib.hasInfix "viewer-only tags matching tag:*-browser") (failuresOf {
          viewers.homestead.casey = {
            port = 3981;
            authKey = "/run/keys/viewer-casey";
            advertiseTags = [ badTag ];
          };
        })
      )
      [
        "tag:moot-wright"
        "tag:moot-homestead"
        "tag:wright-casey"
        "tag:egress"
        "tag:moot-lan"
      ];

    assert lib.any (lib.hasInfix "must not come from the Nix store") (failuresOf {
      viewers.homestead.casey = {
        port = 3981;
        authKey = "${pkgs.hello}/bin/hello";
      };
    });
    assert lib.any (lib.hasInfix "own dedicated authKey") (failuresOf {
      viewers.homestead = {
        casey = {
          port = 3981;
          authKey = "/run/keys/shared-viewer";
        };
        viki = {
          port = 3982;
          authKey = "/run/keys/shared-viewer";
        };
      };
    });
    assert lib.any (lib.hasInfix "not a moot-node@ authKeyFile") (failuresOf {
      viewers.homestead.casey = {
        port = 3981;
        authKey = homesteadNode.members.casey.authKeyFile;
      };
    });
    assert lib.any (lib.hasInfix "op:// reference rather than the credential provider socket path")
      (failuresOf {
        viewers.homestead.casey = {
          port = 3981;
          authKey = "/run/onepassword-credential-provider.sock";
        };
      });
    assert lib.any (lib.hasInfix "requires modules.services.onepassword-systemd-credentials.enable")
      (failuresOf {
        onePasswordEnable = false;
        viewers.homestead.casey = {
          port = 3981;
          authKey = "op://thingstead/thingstead-bootstrap/homestead-casey-browser-authkey";
        };
      });
    true;

  fakeOp = pkgs.writeShellScriptBin "op" ''
    set -euo pipefail
    if [ "''${1:-}" = "read" ] && [ "''${2:-}" = "--no-newline" ]; then
      case "''${3:-}" in
        op://thingstead/thingstead-bootstrap/homestead-casey-browser-authkey)
          printf '%s' 'tskey-auth-synthetic-viewer-casey-0001'
          exit 0
          ;;
        op://thingstead/thingstead-bootstrap/homestead-viki-browser-authkey)
          printf '%s' 'tskey-auth-synthetic-viewer-viki-0002'
          exit 0
          ;;
      esac
    fi
    exit 1
  '';

  dnsServer = pkgs.writers.writePython3 "viewer-test-dns" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import struct
    import sys

    bind_ip, log_path = sys.argv[1], sys.argv[2]
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.bind((bind_ip, 53))


    def parse_qname(data, offset):
        labels = []
        while offset < len(data):
            length = data[offset]
            offset += 1
            if length == 0:
                break
            labels.append(data[offset:offset + length].decode("ascii", "replace"))
            offset += length
        return ".".join(labels), offset


    while True:
        data, addr = sock.recvfrom(4096)
        if len(data) < 12:
            continue
        txid, flags, qdcount = struct.unpack("!HHH", data[:6])
        if qdcount < 1:
            continue
        qname, end = parse_qname(data, 12)
        if end + 4 > len(data):
            continue
        qtype, qclass = struct.unpack("!HH", data[end:end + 4])
        with open(log_path, "a", encoding="utf-8") as f:
            f.write(f"{qname}\n")
        resp_flags = 0x8180 | (flags & 0x0100)
        question = data[12:end + 4]
        if qtype == 1 and qclass == 1:
            header = struct.pack("!HHHHHH", txid, resp_flags, 1, 1, 0, 0)
            answer = struct.pack("!HHHLH4s", 0xC00C, 1, 1, 60, 4, socket.inet_aton("198.51.100.42"))
            sock.sendto(header + question + answer, addr)
        else:
            header = struct.pack("!HHHHHH", txid, resp_flags, 1, 0, 0, 0)
            sock.sendto(header + question, addr)
  '';

  dnsProbe = pkgs.writers.writePython3Bin "dns-probe" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import struct
    import sys

    qname = sys.argv[1]
    resolver = None
    with open("/etc/resolv.conf", encoding="utf-8") as f:
        for line in f:
            parts = line.strip().split()
            if len(parts) >= 2 and parts[0] == "nameserver":
                resolver = parts[1]
                break
    if not resolver:
        sys.exit("no nameserver in /etc/resolv.conf")

    labels = b"".join(bytes([len(p)]) + p.encode("ascii") for p in qname.rstrip(".").split(".")) + b"\x00"
    query = struct.pack("!HHHHHH", 0x1234, 0x0100, 1, 0, 0, 0) + labels + struct.pack("!HH", 1, 1)
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.settimeout(3.0)
    sock.sendto(query, (resolver, 53))
    resp, _ = sock.recvfrom(4096)
    ip = socket.inet_ntoa(resp[-4:])
    print(f"{resolver}:{ip}")
  '';
in
assert evalAssertions;
pkgs.testers.runNixOSTest {
  name = "moot-viewer-host";

  nodes.peer = {
    networking.interfaces.eth1.ipv4.addresses = [
      {
        address = "192.168.1.2";
        prefixLength = 24;
      }
    ];
    networking.interfaces.lo.ipv4.addresses = [
      {
        address = "198.51.100.53";
        prefixLength = 32;
      }
    ];
    networking.firewall.enable = false;
    systemd.services.test-dns = {
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      serviceConfig.ExecStart = "${dnsServer} 198.51.100.53 /run/dns-queries.log";
    };
  };

  nodes.host = {
    imports = [
      inputs.microvm.nixosModules.host
      inputs.impermanence.nixosModules.impermanence
      ../modules/motd.nix
      ../modules/microvm-host
      ../modules/services/onepassword-systemd-credentials.nix
    ];

    networking.hostName = "thingstead-test";
    environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
    networking.interfaces.eth1.ipv4.addresses = [
      {
        address = "192.168.1.1";
        prefixLength = 24;
      }
    ];
    networking.interfaces.eth1.ipv4.routes = [
      {
        address = "198.51.100.0";
        prefixLength = 24;
        via = "192.168.1.2";
      }
    ];
    networking.useNetworkd = true;
    system.stateVersion = "26.05";

    modules.services.onepassword-systemd-credentials = {
      enable = true;
      connectHosts = [ "https://127.0.0.1:8443" ];
      bootstrapTokenFile = "/run/op-bootstrap-token";
      package = fakeOp;
    };

    modules.microvm-host = {
      enable = true;
      baseZfsDataset = "rpool/test";
      mootNodeUplinks = [ "eth1" ];
      mootNodes = {
        homestead = homesteadNode;
        workstead = worksteadNode;
      };
      mootViewers = viewerConfig;
    };

    environment.systemPackages = [
      pkgs.socat
      pkgs.nftables
      pkgs.iproute2
      pkgs.util-linux
      dnsProbe
    ];
  };

  testScript = ''
    import json

    peer.start()
    host.start()
    peer.wait_for_unit("test-dns.service")
    host.wait_for_unit("onepassword-credential-provider.socket")
    host.wait_for_unit("nftables.service")

    # Provide synthetic local bootstrap token and dummy keys for moot-node@.
    host.succeed("install -m 0400 /dev/null /run/op-bootstrap-token && printf 'synthetic-connect-token' > /run/op-bootstrap-token")
    host.succeed("install -d -m 0700 /run/keys")
    for name in ("homestead", "homestead-casey", "homestead-viki", "workstead"):
        host.succeed(f"printf 'tskey-auth-synthetic-node-{name}' > /run/keys/{name}-ts-authkey && chmod 0600 /run/keys/{name}-ts-authkey")

    # Bring up shared host namespaces and viewer firewall for homestead only.
    host.succeed("systemctl start moot-node-netns@homestead.service moot-node-netns@workstead.service")
    host.succeed("systemctl start moot-viewer-firewall@homestead.service")

    # workstead has no viewer firewall table or units.
    host.fail("ip netns exec moot-workstead nft list table inet moot-viewer")
    host.succeed("ip netns exec moot-workstead nft list table inet moot-node")

    # Attach simulated guest tap pair mw-homestead (10.77.0.1) <-> sim-guest (10.77.0.2).
    host.succeed("ip netns add sim-guest")
    host.succeed("ip link add mw-homestead netns moot-homestead type veth peer name guest0 netns sim-guest")
    host.succeed("ip netns exec moot-homestead ip addr add 10.77.0.1/30 dev mw-homestead")
    host.succeed("ip netns exec moot-homestead ip link set mw-homestead up")
    host.succeed("ip netns exec sim-guest ip link set lo up")
    host.succeed("ip netns exec sim-guest ip addr add 10.77.0.2/30 dev guest0")
    host.succeed("ip netns exec sim-guest ip link set guest0 up")
    host.succeed("ip netns exec sim-guest ip route add default via 10.77.0.1")

    # Start simulated guest backend listeners (viewer ports + existing splitter ports + UDP sink).
    for port, label in [
        (3981, "casey-viewer-backend"),
        (3982, "viki-viewer-backend"),
        (3881, "casey-splitter-backend"),
        (3882, "viki-splitter-backend"),
    ]:
        host.succeed(
            f"systemd-run --unit=sim-guest-{port} -p NetworkNamespacePath=/run/netns/sim-guest "
            f"socat TCP-LISTEN:{port},bind=10.77.0.2,fork,reuseaddr SYSTEM:'echo {label}'"
        )
    host.succeed(
        "systemd-run --unit=sim-guest-udp-3981 -p NetworkNamespacePath=/run/netns/sim-guest "
        "socat -u UDP-RECV:3981,bind=10.77.0.2,reuseaddr OPEN:/run/guest-udp-3981,creat,append"
    )

    # Start simulated sibling proxy listeners inside moot-homestead netns.
    host.succeed(
        "systemd-run --unit=sim-proxy-1057 -p NetworkNamespacePath=/run/netns/moot-homestead "
        "socat TCP-LISTEN:1057,bind=10.77.0.1,fork,reuseaddr SYSTEM:'echo member-proxy'"
    )
    host.succeed(
        "systemd-run --unit=sim-tproxy-15001 -p NetworkNamespacePath=/run/netns/moot-homestead "
        "socat TCP-LISTEN:15001,bind=127.0.0.1,fork,reuseaddr SYSTEM:'echo tproxy'"
    )

    def tcp_in_ns(uid, host_ip, port):
        return (
            f"ip netns exec moot-homestead setpriv --reuid={uid} --regid={uid} --clear-groups "
            f"socat -T1 - TCP:{host_ip}:{port},connect-timeout=1 </dev/null"
        )

    casey_uid = int(host.succeed("id -u moot-viewer-homestead-casey").strip())
    viki_uid = int(host.succeed("id -u moot-viewer-homestead-viki").strip())
    nobody_uid = int(host.succeed("id -u nobody").strip())
    assert casey_uid != viki_uid and casey_uid > 0 and viki_uid > 0

    def viewer_output_rejects():
        rules = json.loads(host.succeed("ip netns exec moot-homestead nft -j list chain inet moot-viewer output"))["nftables"]
        exprs = [r["rule"]["expr"] for r in rules if "rule" in r]
        return sum(
            e["counter"]["packets"]
            for expr in exprs
            if any("reject" in e or "drop" in e for e in expr)
            for e in expr
            if "counter" in e
        )

    def viewer_forward_drops():
        rules = json.loads(host.succeed("ip netns exec moot-homestead nft -j list chain inet moot-viewer forward"))["nftables"]
        exprs = [r["rule"]["expr"] for r in rules if "rule" in r]
        return sum(e["counter"]["packets"] for expr in exprs for e in expr if "counter" in e)

    # 1. Positive tests: each viewer reaches its own guest backend port; non-viewer reaches splitter ports.
    assert host.succeed(tcp_in_ns(casey_uid, "10.77.0.2", 3981)).strip() == "casey-viewer-backend"
    assert host.succeed(tcp_in_ns(viki_uid, "10.77.0.2", 3982)).strip() == "viki-viewer-backend"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3881)).strip() == "casey-splitter-backend"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3882)).strip() == "viki-splitter-backend"
    assert host.succeed(tcp_in_ns(0, "10.77.0.2", 3881)).strip() == "casey-splitter-backend"

    # 2. Negative tests: unrelated processes, sibling viewers, and confinement inside moot-homestead netns.
    before_rejects = viewer_output_rejects()
    # Unrelated root and unprivileged processes blocked from both viewer ports.
    host.fail(tcp_in_ns(0, "10.77.0.2", 3981))
    host.fail(tcp_in_ns(0, "10.77.0.2", 3982))
    host.fail(tcp_in_ns(nobody_uid, "10.77.0.2", 3981))
    host.fail(tcp_in_ns(nobody_uid, "10.77.0.2", 3982))
    # Cross-viewer sibling proxies blocked from each other's viewer port.
    host.fail(tcp_in_ns(casey_uid, "10.77.0.2", 3982))
    host.fail(tcp_in_ns(viki_uid, "10.77.0.2", 3981))
    # Viewers confined away from non-viewer guest ports and sibling host-netns proxies.
    host.fail(tcp_in_ns(casey_uid, "10.77.0.2", 3881))
    host.fail(tcp_in_ns(viki_uid, "10.77.0.2", 3882))
    host.fail(tcp_in_ns(casey_uid, "10.77.0.1", 1057))
    host.fail(tcp_in_ns(casey_uid, "127.0.0.1", 15001))
    # UDP to viewer port dropped even from the owning viewer user.
    host.succeed(
        f"ip netns exec moot-homestead setpriv --reuid={casey_uid} --regid={casey_uid} --clear-groups "
        "sh -c 'echo udp-probe | socat -u - UDP:10.77.0.2:3981 || true'"
    )
    host.fail("test -s /run/guest-udp-3981")

    after_rejects = viewer_output_rejects()
    assert after_rejects >= before_rejects + 10, f"expected >= 10 viewer output rejects, got {after_rejects - before_rejects}"

    # 3. Real moot-node@ sibling service running in moot-homestead netns is also blocked from viewer ports.
    host.succeed("systemctl start moot-node@homestead-casey.service")
    host.wait_until_succeeds("test -S /var/lib/private/moot-nodes/homestead-casey/localapi.sock")
    node_pid = int(host.succeed("systemctl show -P MainPID moot-node@homestead-casey.service").strip())
    node_uid = int(host.succeed(f"stat -c %u /proc/{node_pid}").strip())
    assert node_uid not in (0, casey_uid, viki_uid)
    host.fail(tcp_in_ns(node_uid, "10.77.0.2", 3981))
    host.fail(tcp_in_ns(node_uid, "10.77.0.2", 3982))
    assert host.succeed(tcp_in_ns(node_uid, "10.77.0.2", 3881)).strip() == "casey-splitter-backend"

    # 4. Forwarding to viewer ports via uplink is blocked and counted (even with ip_forward=1 in netns).
    before_fwd = viewer_forward_drops()
    host.succeed("ip route replace 10.77.0.2/32 via 172.31.255.2 dev mn-homestead")
    host.fail("socat -T1 - TCP:10.77.0.2:3981,connect-timeout=1 </dev/null")
    host.succeed("ip netns exec moot-homestead sysctl -qw net.ipv4.ip_forward=1")
    host.fail("socat -T1 - TCP:10.77.0.2:3981,connect-timeout=1 </dev/null")
    host.succeed("ip netns exec moot-homestead sysctl -qw net.ipv4.ip_forward=0")
    host.succeed("ip route del 10.77.0.2/32 via 172.31.255.2 dev mn-homestead")
    after_fwd = viewer_forward_drops()
    assert after_fwd > before_fwd, f"expected forwarded viewer packet drop counter to increase ({before_fwd} -> {after_fwd})"

    # 5. Start real moot-viewer@ units: exact-unit 1Password credentials, separate persistent state, cmdline, bootstrap DNS.
    host.succeed("systemctl start moot-viewer@homestead-casey.service moot-viewer@homestead-viki.service")
    for member, port, expected_uid in [
        ("casey", 3981, casey_uid),
        ("viki", 3982, viki_uid),
    ]:
        unit = f"moot-viewer@homestead-{member}.service"
        state_dir = f"/var/lib/moot-viewers/homestead-{member}"
        host.wait_until_succeeds(f"test -S {state_dir}/localapi.sock")
        assert host.succeed(f"systemctl is-active {unit}").strip() == "active"

        # State directory permissions, ownership, and separation from moot-nodes.
        mode = host.succeed(f"stat -c %a {state_dir}").strip()
        owner_uid = int(host.succeed(f"stat -c %u {state_dir}").strip())
        assert mode == "700", f"{state_dir} mode = {mode}, want 700"
        assert owner_uid == expected_uid, f"{state_dir} owner = {owner_uid}, want {expected_uid}"

        pid = int(host.succeed(f"systemctl show -P MainPID {unit}").strip())
        proc_uid = int(host.succeed(f"stat -c %u /proc/{pid}").strip())
        assert proc_uid == expected_uid, f"{unit} running as {proc_uid}, want {expected_uid}"

        cmdline = host.succeed(f"tr '\\0' ' ' < /proc/{pid}/cmdline")
        assert f"-hostname wright-{member}-browser " in cmdline, cmdline
        assert f"-dir {state_dir} " in cmdline, cmdline
        assert f"-https-port 443:10.77.0.2:{port} " in cmdline, cmdline
        assert "-response-header-timeout 0 " in cmdline, cmdline
        assert f"-localapi-socket {state_dir}/localapi.sock" in cmdline, cmdline
        for forbidden in ("-exit-node", "-dns-resolver", "-http-proxy", "-socks5", "-transparent-tcp", "-transparent-udp", "-advertise-tags", "-node-user-tag", "-node-users"):
            assert forbidden not in cmdline, f"unexpected {forbidden} in {cmdline}"

        # Working bootstrap DNS inside the running viewer unit's mount + network namespace.
        resolv = host.succeed(f"nsenter -t {pid} -m -- cat /etc/resolv.conf").strip()
        assert resolv == "nameserver 198.51.100.53", f"unexpected resolv.conf: {resolv!r}"
        dns_out = host.succeed(
            f"nsenter -t {pid} -m -n -- setpriv --reuid={expected_uid} --regid={expected_uid} --clear-groups "
            f"dns-probe viewer-{member}.bootstrap.test"
        ).strip()
        assert dns_out == "198.51.100.53:198.51.100.42", f"bootstrap DNS failed: {dns_out!r}"

    # Verify peer DNS server received both real ts-plug bootstrap queries and our probes.
    peer.wait_until_succeeds("grep -q 'viewer-casey.bootstrap.test' /run/dns-queries.log")
    peer.wait_until_succeeds("grep -q 'viewer-viki.bootstrap.test' /run/dns-queries.log")

    # 6. Exact-unit credential authorization: an unauthorized unit cannot fetch ts-authkey.
    host.fail(
        "systemd-run --wait --unit=unauthorized-viewer-probe "
        "-p LoadCredential=ts-authkey:/run/onepassword-credential-provider.sock /bin/true"
    )

    # 7. Per-viewer and firewall restart isolation: moot-node@ and sibling viewer stay undisturbed.
    netns_ts_before = host.succeed("systemctl show -P ExecMainStartTimestampMonotonic moot-node-netns@homestead.service").strip()
    node_pid_before = host.succeed("systemctl show -P MainPID moot-node@homestead-casey.service").strip()
    viki_pid_before = host.succeed("systemctl show -P MainPID moot-viewer@homestead-viki.service").strip()

    host.succeed("systemctl restart moot-viewer@homestead-casey.service")
    host.wait_until_succeeds("test -S /var/lib/moot-viewers/homestead-casey/localapi.sock")
    assert host.succeed("systemctl show -P ExecMainStartTimestampMonotonic moot-node-netns@homestead.service").strip() == netns_ts_before
    assert host.succeed("systemctl show -P MainPID moot-node@homestead-casey.service").strip() == node_pid_before
    assert host.succeed("systemctl show -P MainPID moot-viewer@homestead-viki.service").strip() == viki_pid_before

    host.succeed("systemctl restart moot-viewer-firewall@homestead.service")
    assert host.succeed("systemctl show -P ExecMainStartTimestampMonotonic moot-node-netns@homestead.service").strip() == netns_ts_before
    assert host.succeed("systemctl show -P MainPID moot-node@homestead-casey.service").strip() == node_pid_before
    # Rules still hold after firewall reload.
    assert host.succeed(tcp_in_ns(casey_uid, "10.77.0.2", 3981)).strip() == "casey-viewer-backend"
    host.fail(tcp_in_ns(0, "10.77.0.2", 3981))
  '';
}

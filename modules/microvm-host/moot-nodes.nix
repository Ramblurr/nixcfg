{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.microvm-host;
  nodes = cfg.mootNodes;
  ipv4 = import ../../lib/ipv4.nix { inherit lib; };
  nonPublic = import ../../config/non-public-ipv4.nix;
  nftSet = values: "{ ${lib.concatStringsSep ", " values} }";
  uplinkIds = ''"mn-*"'';
  uplinks = nftSet (map (iface: ''"${iface}"'') cfg.mootNodeUplinks);
  ip = lib.getExe' pkgs.iproute2 "ip";
  transparentAddress = "127.0.0.1:15001";
  netnsUnit = vm: "moot-node-netns@${vm}.service";
  etcFile = instance: suffix: "moot-nodes/${instance}.${suffix}";
  duplicates = list: lib.filter (x: lib.count (y: y == x) list > 1) (lib.unique list);

  memberInstance = vm: id: "${vm}-${id}";
  instances = lib.concatMapAttrs (
    vm: node:
    {
      ${vm} = {
        inherit vm node;
        inherit (node)
          hostname
          advertiseTags
          authKeyFile
          endpoint
          builder
          proxyPort
          t3Port
          ;
        ingressPort =
          if
            node.builder == null && (guests.${vm}.modules.microvm-guest.mootWright.enableBaseWright or true)
          then
            node.t3Port
          else
            null;
        capture = true;
      };
    }
    // lib.mapAttrs' (
      id: member:
      lib.nameValuePair (memberInstance vm id) (
        member
        // {
          inherit vm node;
          endpoint = null;
          builder = null;
          capture = false;
        }
      )
    ) node.members
  ) nodes;
  proxyPorts = node: [ node.proxyPort ] ++ lib.mapAttrsToList (_: m: m.proxyPort) node.members;
  t3Ports = node: [ node.t3Port ] ++ lib.mapAttrsToList (_: m: m.t3Port) node.members;
  ingressPorts = node: [ node.t3Port ] ++ lib.mapAttrsToList (_: m: m.ingressPort) node.members;

  linkOption =
    description:
    lib.mkOption {
      inherit (ipv4) type;
      inherit description;
    };
  prefixOption = lib.mkOption {
    type = lib.types.ints.between 1 32;
    default = 30;
    description = "Prefix length of the link.";
  };

  linkFailures =
    vm: node:
    let
      tap = ipv4.subnet node.tap.hostAddress node.tap.prefixLength;
      uplink = ipv4.subnet node.uplink.hostAddress node.uplink.prefixLength;
      scope = "modules.microvm-host.mootNodes.${vm}";
    in
    lib.optional (!ipv4.isLink node.tap.hostAddress node.tap.guestAddress node.tap.prefixLength)
      "${scope}.tap needs hostAddress and guestAddress to be distinct host addresses of one /${toString node.tap.prefixLength}."
    ++
      lib.optional (!ipv4.isLink node.uplink.hostAddress node.uplink.nodeAddress node.uplink.prefixLength)
        "${scope}.uplink needs hostAddress and nodeAddress to be distinct host addresses of one /${toString node.uplink.prefixLength}."
    ++ lib.optional (ipv4.overlaps tap uplink) "${scope} uplink overlaps its tap subnet.";

  endpoints = lib.filterAttrs (_: node: node.endpoint != null) nodes;
  endpointString = node: "${node.endpoint.address}:${toString node.endpoint.port}";
  duplicateEndpoints = duplicates (lib.mapAttrsToList (_: endpointString) endpoints);
  peerElements = map (peer: "${peer.address} . ${toString peer.port}") cfg.mootNodePeers;
  endpointDnat = lib.concatStrings (
    lib.mapAttrsToList (_: node: ''
      iifname ${uplinks} ip daddr ${node.endpoint.address} udp dport ${toString node.endpoint.port} ip saddr ${nftSet node.endpoint.allowFrom} dnat ip to ${node.uplink.nodeAddress}
    '') endpoints
  );

  duplicateUplinkIds = duplicates (lib.mapAttrsToList (_: node: node.uplink.id) nodes);
  duplicateInstances = duplicates (
    lib.concatLists (
      lib.mapAttrsToList (
        vm: node: [ vm ] ++ map (memberInstance vm) (builtins.attrNames node.members)
      ) nodes
    )
  );
  memberFailures =
    vm: node:
    let
      scope = "modules.microvm-host.mootNodes.${vm}";
      clash =
        what: ports:
        lib.optional (duplicates ports != [ ])
          "${scope} and its members share ${what}: ${
            lib.concatMapStringsSep ", " toString (duplicates ports)
          }";
    in
    lib.optionals (node.members != { }) (
      lib.optional (node.builder != null) "${scope} is a builder's node and cannot have members."
      ++ clash "proxy ports" (proxyPorts node)
      ++ clash "T3 ports" (t3Ports node)
      ++ clash "ingress ports" (ingressPorts node)
      ++ map (id: "${scope}.members.${id} needs an id of lowercase letters, digits and dashes.") (
        lib.filter (id: builtins.match "[a-z][a-z0-9-]*" id == null) (builtins.attrNames node.members)
      )
    );
  uplinkSubnets = lib.mapAttrsToList (vm: node: {
    inherit vm;
    subnet = ipv4.subnet node.uplink.hostAddress node.uplink.prefixLength;
  }) nodes;
  overlappingUplinks = lib.concatLists (
    lib.imap0 (
      i: a:
      map (b: "${a.vm}/${b.vm}") (
        lib.filter (b: ipv4.overlaps a.subnet b.subnet) (lib.drop (i + 1) uplinkSubnets)
      )
    ) uplinkSubnets
  );

  inherit (cfg) guests;
  guestOf = vm: guests.${vm}.modules.microvm-guest;
  isMootVm = vm: (guestOf vm).mootVm.enable or false;
  guestFailures =
    vm: node:
    let
      guest = guestOf vm;
      inherit (guest.mootVm) network;
      role =
        if node.builder == null then
          {
            name = "wright";
            enabled = guest.mootWright.enable or false;
            port.t3Port = [
              node.t3Port
              guest.mootWright.t3Port
            ];
            members = [
              (lib.mapAttrs (_: m: { inherit (m) proxyPort t3Port ingressPort; }) node.members)
              (lib.listToAttrs (
                map (
                  m:
                  lib.nameValuePair m.id {
                    inherit (m) proxyPort t3Port;
                    ingressPort = if m.phone then m.splitterPort else m.t3Port;
                  }
                ) (guest.mootWright.members or [ ])
              ))
            ];
          }
        else
          {
            name = "builder";
            enabled = guest.mootBuilder.enable or false;
            port.daemonPort = [
              node.builder.daemonPort
              guest.mootBuilder.daemonPort
            ];
            members = [
              { }
              { }
            ];
          };
      shared = {
        "tap.id" = [
          node.tap.id
          network.tapId
        ];
        "tap.hostAddress" = [
          node.tap.hostAddress
          network.hostAddress
        ];
        "tap.guestAddress" = [
          node.tap.guestAddress
          network.guestAddress
        ];
        "tap.prefixLength" = [
          node.tap.prefixLength
          network.prefixLength
        ];
        dnsResolver = [
          node.dnsResolver
          network.dnsResolver
        ];
        proxyPort = [
          node.proxyPort
          network.proxyPort
        ];
      }
      // role.port;
    in
    if !role.enabled then
      [ "modules.microvm-host.mootNodes.${vm} names a MicroVM that is not a Moot ${role.name}." ]
    else
      lib.concatLists (
        lib.mapAttrsToList (
          field: values:
          lib.optional (lib.head values != lib.last values)
            "modules.microvm-host.mootNodes.${vm} disagrees with its guest on ${field}: ${toString (lib.head values)} here, ${toString (lib.last values)} in the guest."
        ) shared
      )
      ++ lib.optional (
        lib.head role.members != lib.last role.members
      ) "modules.microvm-host.mootNodes.${vm} disagrees with its guest on its members' ids or ports.";

  failures =
    lib.optional (nodes != { } && cfg.mootNodeUplinks == [ ])
      "modules.microvm-host.mootNodeUplinks must name at least one uplink interface for modules.microvm-host.mootNodes."
    ++ lib.optional (
      duplicateUplinkIds != [ ]
    ) "modules.microvm-host.mootNodes share uplink ids: ${lib.concatStringsSep ", " duplicateUplinkIds}"
    ++ lib.optional (
      duplicateEndpoints != [ ]
    ) "modules.microvm-host.mootNodes share endpoints: ${lib.concatStringsSep ", " duplicateEndpoints}"
    ++
      lib.optional (overlappingUplinks != [ ])
        "modules.microvm-host.mootNodes have overlapping uplink subnets: ${lib.concatStringsSep ", " overlappingUplinks}"
    ++
      lib.optional (duplicateInstances != [ ])
        "modules.microvm-host.mootNodes and their members share node names: ${lib.concatStringsSep ", " duplicateInstances}"
    ++ lib.concatLists (lib.mapAttrsToList memberFailures nodes)
    ++ lib.concatLists (lib.mapAttrsToList linkFailures nodes)
    ++ lib.concatLists (
      lib.mapAttrsToList guestFailures (lib.filterAttrs (vm: _: guests ? ${vm}) nodes)
    )
    ++ map (vm: "Moot MicroVM ${vm} has no modules.microvm-host.mootNodes record.") (
      lib.filter (vm: isMootVm vm && !(nodes ? ${vm})) (builtins.attrNames guests)
    );

  setupNamespace = pkgs.writeShellScript "moot-node-netns" ''
    set -euo pipefail
    ns="moot-$1"
    in_ns() { ip netns exec "$ns" "$@"; }

    ip netns delete "$ns" 2>/dev/null || true
    ip link delete "$MOOT_UPLINK" 2>/dev/null || true
    ip netns add "$ns"
    in_ns sysctl -qw net.ipv6.conf.all.disable_ipv6=1 net.ipv6.conf.default.disable_ipv6=1 net.ipv4.ip_nonlocal_bind=1
    in_ns nft -f - <<EOF
    table inet moot-node {
      chain prerouting {
        type filter hook prerouting priority mangle; policy accept;
        iifname != "$MOOT_TAP" return
        meta nfproto != ipv4 counter drop
        ip saddr != $MOOT_GUEST counter drop
        ct direction reply ip daddr $MOOT_TAP_HOST accept
        ip daddr $MOOT_TAP_HOST tcp dport { $MOOT_PROXY_PORTS } accept
        meta l4proto { tcp, udp } tproxy ip to ${transparentAddress} meta mark set 1 accept
        counter drop
      }
      chain forward {
        type filter hook forward priority filter; policy drop;
      }
    }
    EOF
    in_ns ip link set lo up
    in_ns ip rule add fwmark 1 lookup 100
    in_ns ip route add local 0.0.0.0/0 dev lo table 100

    ip link add "$MOOT_UPLINK" type veth peer name uplink netns "$ns"
    ip addr add "$MOOT_UPLINK_HOST/$MOOT_UPLINK_PREFIX" dev "$MOOT_UPLINK"
    ip link set "$MOOT_UPLINK" up
    in_ns ip addr add "$MOOT_UPLINK_NODE/$MOOT_UPLINK_PREFIX" dev uplink
    in_ns ip link set uplink up
    in_ns ip route add default via "$MOOT_UPLINK_HOST"
  '';

  startNode = pkgs.writeShellScript "moot-node" ''
    set -euo pipefail
    TS_AUTHKEY="$(< "$CREDENTIALS_DIRECTORY/ts-authkey")"
    export TS_AUTHKEY
    if [ -n "$MOOT_SSH_STDIO" ]; then
      install -D -m 0600 "$CREDENTIALS_DIRECTORY/ssh-host-key" "$STATE_DIRECTORY/ssh/ssh_host_ed25519_key"
      ingress=(-ssh-stdio "$MOOT_SSH_STDIO" -ssh-allow-tags "$MOOT_SSH_ALLOW_TAGS")
    elif [ -n "$MOOT_T3_PORT" ]; then
      ingress=(-https-port "443:$MOOT_GUEST:$MOOT_T3_PORT")
    else
      ingress=(-no-default-https)
    fi
    exec ${lib.getExe pkgs.ts-plug} \
      -hostname "$MOOT_HOSTNAME" \
      -dir "$STATE_DIRECTORY" \
      "''${ingress[@]}" \
      -response-header-timeout 0 \
      -http-proxy "$MOOT_TAP_HOST:$MOOT_PROXY_PORT" \
      -exit-node "$MOOT_EXIT_NODE" \
      -dns-resolver "$MOOT_DNS_RESOLVER:53" \
      ''${MOOT_TRANSPARENT:+-transparent-tcp "$MOOT_TRANSPARENT" -transparent-udp "$MOOT_TRANSPARENT"} \
      -localapi-socket "$STATE_DIRECTORY/localapi.sock" \
      ''${MOOT_PORT:+-port "$MOOT_PORT"} \
      ''${MOOT_STATIC_ENDPOINT:+-static-endpoint "$MOOT_STATIC_ENDPOINT"} \
      ''${MOOT_ADVERTISE_TAGS:+-advertise-tags "$MOOT_ADVERTISE_TAGS"}
  '';

  inNamespace = vm: {
    overrideStrategy = "asDropin";
    bindsTo = [ (netnsUnit vm) ];
    after = [ (netnsUnit vm) ];
    serviceConfig.NetworkNamespacePath = "/run/netns/moot-${vm}";
  };
in
{
  options.modules.microvm-host = {
    mootNodeUplinks = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Host interfaces through which Moot tailnet nodes reach the public internet.";
    };
    mootNodePeers = lib.mkOption {
      type = lib.types.listOf (
        lib.types.submodule {
          options = {
            address = linkOption "LAN IPv4 address of the peer's WireGuard socket.";
            port = lib.mkOption {
              type = lib.types.port;
              description = "UDP port of the peer's WireGuard socket.";
            };
          };
        }
      );
      default = [ ];
      description = ''
        WireGuard sockets of tailnet peers on the LAN, such as ward's nodes,
        that the nodes' own UDP may reach directly through an uplink. Every
        other private address stays closed to them.
      '';
    };
    mootNodes = lib.mkOption {
      default = { };
      description = ''
        The tailnet node of each Moot MicroVM, an agent VM or a builder,
        keyed by VM name. The host runs the node in a network namespace that
        also holds the VM's tap, so everything the VM sends reaches only the
        node.
      '';
      type = lib.types.attrsOf (
        lib.types.submodule (
          { name, ... }:
          {
            options = {
              tap = {
                id = lib.mkOption {
                  type = lib.types.strMatching "[a-zA-Z0-9-]{1,15}";
                  description = "Tap interface name; the guest's microvm.interfaces id.";
                };
                hostAddress = linkOption "The node's IPv4 address on the tap, the guest's gateway.";
                guestAddress = linkOption "The guest's IPv4 address on the tap.";
                prefixLength = prefixOption;
              };
              uplink = {
                id = lib.mkOption {
                  type = lib.types.strMatching "mn-[a-z0-9-]{1,12}";
                  description = "Host-side name of the veth that carries the node's own traffic.";
                };
                hostAddress = linkOption "The host's IPv4 address on the uplink, the node's gateway.";
                nodeAddress = linkOption "The node's IPv4 address on the uplink.";
                prefixLength = prefixOption;
              };
              endpoint = lib.mkOption {
                default = null;
                description = ''
                  A host address on which LAN peers reach the node's
                  WireGuard. The node listens on the port, advertises
                  address:port, and the host forwards it to the node.
                '';
                type = lib.types.nullOr (
                  lib.types.submodule {
                    options = {
                      address = linkOption "Host LAN IPv4 address that peers send the node's WireGuard traffic to.";
                      port = lib.mkOption {
                        type = lib.types.port;
                        description = "UDP port of the node's WireGuard, on the host address and in the namespace.";
                      };
                      allowFrom = lib.mkOption {
                        type = lib.types.nonEmptyListOf ipv4.type;
                        description = "LAN IPv4 addresses whose packets the host forwards to the node's WireGuard.";
                      };
                    };
                  }
                );
              };
              hostname = lib.mkOption {
                type = lib.types.strMatching "[a-zA-Z0-9-]+";
                default = name;
                defaultText = lib.literalExpression "<name>";
                description = "Tailnet hostname of the node.";
              };
              advertiseTags = lib.mkOption {
                type = lib.types.listOf (lib.types.strMatching "tag:[a-zA-Z0-9-]+");
                default = [ ];
                description = ''
                  ACL tags the node requests. Required when the auth key file
                  holds an OAuth client secret (tskey-client-...); leave empty
                  for a pre-tagged auth key (tskey-auth-...).
                '';
              };
              authKeyFile = lib.mkOption {
                type = lib.types.strMatching "/.+";
                description = "Host path of the node's Tailscale auth key or OAuth client secret.";
              };
              exitNode = lib.mkOption {
                type = lib.types.strMatching "[a-zA-Z0-9.:-]+";
                default = "ward";
                description = "Exit node carrying the VM's traffic outside the tailnet.";
              };
              dnsResolver = lib.mkOption {
                inherit (ipv4) type;
                description = "Public numeric DNS server the guest uses and the node queries through the exit node.";
              };
              t3Port = lib.mkOption {
                type = lib.types.port;
                default = 3780;
                description = "Guest port forwarded from tailnet HTTPS when the base wright is enabled.";
              };
              builder = lib.mkOption {
                default = null;
                description = ''
                  Makes this a builder's node. Instead of HTTPS for T3, it
                  serves SSH on tailnet port 22 under its own host key,
                  without client keys, to the nodes holding one of allowTags.
                  Each session gets its own nix-daemon --stdio at
                  guestAddress:daemonPort.
                '';
                type = lib.types.nullOr (
                  lib.types.submodule {
                    options = {
                      allowTags = lib.mkOption {
                        type = lib.types.nonEmptyListOf (lib.types.strMatching "tag:[a-zA-Z0-9-]+");
                        description = "Tags of the agent VMs that build here. One builder serves one trust tier.";
                      };
                      daemonPort = lib.mkOption {
                        type = lib.types.port;
                        default = 7700;
                        description = "Guest port of the builder's nix-daemon --stdio socket.";
                      };
                      hostKeyFile = lib.mkOption {
                        type = lib.types.strMatching "/.+";
                        description = "Host path of the node's ed25519 SSH host key, which the agents pin.";
                      };
                    };
                  }
                );
              };
              proxyPort = lib.mkOption {
                type = lib.types.port;
                default = 1056;
                description = "Port of the node's HTTP proxy on the tap.";
              };
              members = lib.mkOption {
                default = { };
                description = ''
                  Member nodes of an agent VM, keyed by member id, one per
                  member wright. Each runs as moot-node@<vm>-<id> in the VM's
                  namespace under its own tailnet identity, with an HTTP proxy
                  on the tap and HTTPS on 443 to the member's ingressPort. Only the
                  VM's own node captures the VM's other flows, and the member
                  nodes share its exit node and DNS resolver.
                '';
                type = lib.types.attrsOf (
                  lib.types.submodule (
                    { config, ... }:
                    {
                      options = {
                        hostname = lib.mkOption {
                          type = lib.types.strMatching "[a-zA-Z0-9-]+";
                          description = "Tailnet hostname of the member node.";
                        };
                        advertiseTags = lib.mkOption {
                          type = lib.types.listOf (lib.types.strMatching "tag:[a-zA-Z0-9-]+");
                          default = [ ];
                          description = "ACL tags the member node requests; empty for a pre-tagged auth key.";
                        };
                        authKeyFile = lib.mkOption {
                          type = lib.types.strMatching "/.+";
                          description = "Host path of the member node's Tailscale auth key.";
                        };
                        proxyPort = lib.mkOption {
                          type = lib.types.port;
                          description = "Port of the member node's HTTP proxy on the tap.";
                        };
                        t3Port = lib.mkOption {
                          type = lib.types.port;
                          description = "Guest port of the member's T3.";
                        };
                        ingressPort = lib.mkOption {
                          type = lib.types.port;
                          default = config.t3Port;
                          defaultText = lib.literalExpression "t3Port";
                          description = ''
                            Guest port the member node serves on tailnet 443: the
                            member's T3, or the member's splitter when the phone
                            bridge is on.
                          '';
                        };
                      };
                    }
                  )
                );
              };
            };
          }
        )
      );
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        assertions = map (message: {
          assertion = false;
          inherit message;
        }) failures;
      }
      (lib.mkIf (nodes != { }) {
        boot.kernel.sysctl."net.ipv4.conf.all.forwarding" = true;
        # networkd writes its global setting over the sysctl when one is set.
        systemd.network.config.networkConfig.IPv4Forwarding = true;

        environment.etc = lib.concatMapAttrs (name: instance: {
          ${etcFile name "env"}.text =
            let
              inherit (instance) node endpoint builder;
            in
            ''
              MOOT_TAP=${node.tap.id}
              MOOT_TAP_HOST=${node.tap.hostAddress}
              MOOT_GUEST=${node.tap.guestAddress}
              MOOT_UPLINK=${node.uplink.id}
              MOOT_UPLINK_HOST=${node.uplink.hostAddress}
              MOOT_UPLINK_NODE=${node.uplink.nodeAddress}
              MOOT_UPLINK_PREFIX=${toString node.uplink.prefixLength}
              MOOT_HOSTNAME=${instance.hostname}
              MOOT_ADVERTISE_TAGS=${lib.concatStringsSep "," instance.advertiseTags}
              MOOT_PORT=${lib.optionalString (endpoint != null) (toString endpoint.port)}
              MOOT_STATIC_ENDPOINT=${lib.optionalString (endpoint != null) (endpointString instance)}
              MOOT_EXIT_NODE=${node.exitNode}
              MOOT_DNS_RESOLVER=${node.dnsResolver}
              MOOT_T3_PORT=${toString instance.ingressPort}
              MOOT_SSH_STDIO=${
                lib.optionalString (builder != null) "${node.tap.guestAddress}:${toString builder.daemonPort}"
              }
              MOOT_SSH_ALLOW_TAGS=${
                lib.optionalString (builder != null) (lib.concatStringsSep "," builder.allowTags)
              }
              MOOT_PROXY_PORT=${toString instance.proxyPort}
              MOOT_PROXY_PORTS=${lib.concatMapStringsSep "," toString (proxyPorts node)}
              MOOT_TRANSPARENT=${lib.optionalString instance.capture transparentAddress}
            '';
          ${etcFile name "resolv.conf"}.text = ''
            nameserver ${instance.node.dnsResolver}
          '';
        }) instances;

        environment.persistence."/persist".directories = [ "/var/lib/private/moot-nodes" ];

        systemd.services = {
          "moot-node-netns@" = {
            description = "Network namespace of Moot node %i";
            # nftables.service deletes its tables on stop, which would leave
            # the uplink unfiltered; reloads keep them in place.
            bindsTo = [ "nftables.service" ];
            after = [
              "nftables.service"
              "network.target"
            ];
            partOf = [ "microvm@%i.service" ];
            restartIfChanged = false;
            path = [
              pkgs.iproute2
              pkgs.nftables
              pkgs.procps
            ];
            serviceConfig = {
              Type = "oneshot";
              RemainAfterExit = true;
              EnvironmentFile = "/etc/${etcFile "%i" "env"}";
              ExecStart = "${setupNamespace} %i";
              ExecStopPost = [
                "-${ip} netns delete moot-%i"
                "-${ip} link delete $MOOT_UPLINK"
              ];
            };
          };
          "moot-node@" = {
            description = "Tailnet node %i of a Moot MicroVM";
            environment.TS_NO_LOGS_NO_SUPPORT = "true";
            serviceConfig = {
              EnvironmentFile = "/etc/${etcFile "%i" "env"}";
              BindReadOnlyPaths = [ "/etc/${etcFile "%i" "resolv.conf"}:/etc/resolv.conf" ];
              DynamicUser = true;
              User = "moot-node-%i";
              StateDirectory = "moot-nodes/%i";
              StateDirectoryMode = "0700";
              ExecStart = startNode;
              # IP_TRANSPARENT needs CAP_NET_RAW, and UDP replies leave from
              # the original destination port, such as 53.
              AmbientCapabilities = [
                "CAP_NET_RAW"
                "CAP_NET_BIND_SERVICE"
              ];
              CapabilityBoundingSet = [
                "CAP_NET_RAW"
                "CAP_NET_BIND_SERVICE"
              ];
              Restart = "on-failure";
              RestartSec = 5;
            };
          };
        }
        // lib.concatMapAttrs (vm: node: {
          "microvm@${vm}" = inNamespace vm // {
            wants = [
              "moot-node@${vm}.service"
            ]
            ++ map (id: "moot-node@${memberInstance vm id}.service") (builtins.attrNames node.members);
          };
          "microvm-tap-interfaces@${vm}" = lib.recursiveUpdate (inNamespace vm) {
            serviceConfig.ExecStartPost = "${ip} addr replace ${node.tap.hostAddress}/${toString node.tap.prefixLength} dev ${node.tap.id}";
          };
        }) nodes
        // lib.concatMapAttrs (name: instance: {
          "moot-node@${name}" = lib.recursiveUpdate (inNamespace instance.vm) {
            serviceConfig.LoadCredential = [
              "ts-authkey:${instance.authKeyFile}"
            ]
            ++ lib.optional (instance.builder != null) "ssh-host-key:${instance.builder.hostKeyFile}";
          };
        }) instances;

        networking.nftables.enable = true;
        networking.nftables.tables.moot-nodes = {
          family = "inet";
          content = ''
            set moot-peers {
              type ipv4_addr . inet_service
              ${lib.optionalString (peerElements != [ ]) "elements = ${nftSet peerElements}"}
            }
            chain prerouting {
              type nat hook prerouting priority dstnat; policy accept;
              ${endpointDnat}
            }
            chain input {
              type filter hook input priority filter; policy accept;
              iifname ${uplinkIds} counter drop
            }
            chain forward {
              type filter hook forward priority filter; policy drop;
              iifname ${uplinkIds} oifname ${uplinks} meta nfproto ipv4 ct direction reply ct status dnat accept
              iifname ${uplinkIds} oifname ${uplinks} ip daddr . udp dport @moot-peers counter accept
              iifname ${uplinkIds} oifname ${uplinks} ip daddr != ${nftSet nonPublic} accept
              iifname ${uplinks} oifname ${uplinkIds} ct state { established, related } accept
              iifname ${uplinks} oifname ${uplinkIds} ct status dnat accept
              counter drop
            }
            chain postrouting {
              type nat hook postrouting priority srcnat; policy accept;
              iifname ${uplinkIds} oifname ${uplinks} masquerade
            }
          '';
        };
      })
    ]
  );
}

{
  configurations,
  lib,
  pkgs,
  hosts ? [ "dewey" ],
  managementInterface ? "mgmt",
}:
let
  ipv4 = import ../lib/ipv4.nix { inherit lib; };
  cidrContains = cidr: address: ipv4.overlaps (ipv4.fromCidr cidr) (ipv4.fromCidr "${address}/32");
  addressOf = cidr: builtins.head (lib.splitString "/" cidr);

  externalAuthServices =
    cfg:
    builtins.attrNames (
      lib.filterAttrs (
        _: unit:
        lib.any (name: lib.hasSuffix "__AUTH__METHOD" name && unit.environment.${name} == "External") (
          builtins.attrNames (unit.environment or { })
        )
      ) cfg.systemd.services
    );
  upstreamPort = route: lib.toInt (builtins.head (builtins.match ".*:([0-9]+)/?" route.upstream));
  namespaceOf =
    cfg: name:
    lib.findFirst (namespace: builtins.elem "${name}.service" namespace.services) null (
      builtins.attrValues cfg.modules.networking.systemd-netns-private.namespaces
    );

  orderingFailures = lib.concatMap (
    host:
    let
      cfg = configurations.${host}.config;
    in
    map (name: "${host}: ${name}") (
      builtins.filter (
        name:
        let
          unit = cfg.systemd.services.${name};
        in
        !(
          cfg.modules.services.caddy.protectedRoutes ? ${name}
          && namespaceOf cfg name != null
          && builtins.elem "nftables.service" unit.requires
          && builtins.elem "nftables.service" unit.after
        )
      ) (externalAuthServices cfg)
    )
  ) hosts;

  forwardDrops = map (
    host:
    let
      cfg = configurations.${host}.config;
    in
    {
      inherit host;
      ruleset = lib.last (
        lib.splitString " " (lib.last cfg.systemd.services.nftables.serviceConfig.ExecStart)
      );
      expected = map (name: {
        service = name;
        port = upstreamPort cfg.modules.services.caddy.protectedRoutes.${name};
        iface = (namespaceOf cfg name).hostIface;
      }) (builtins.filter (name: namespaceOf cfg name != null) (externalAuthServices cfg));
    }
  ) hosts;

  egressFailures = lib.concatMap (
    host:
    let
      cfg = configurations.${host}.config;
      namespaces = lib.filterAttrs (
        _: namespace: namespace.egress != null
      ) cfg.modules.networking.systemd-netns-private.namespaces;
    in
    lib.optional (namespaces == { }) "${host}: no namespace with egress"
    ++ lib.mapAttrsToList (name: _: "${host}: ${name}") (
      lib.filterAttrs (
        name: namespace:
        let
          commands =
            map (lib.removePrefix "-")
              cfg.systemd.services."systemd-netns-private-access-${name}".serviceConfig.ExecStart;
          parsed =
            pattern:
            builtins.filter (match: match != null) (
              map (command: builtins.match ".*/bin/${pattern}" command) commands
            );
          nsAddress = addressOf namespace.nsAddr;
          inherit (namespace.egress) interface gateway;
          table = toString namespace.egress.routingTable;
          covers = pattern: lib.any (match: cidrContains (builtins.head match) nsAddress) (parsed pattern);
        in
        !(
          interface != managementInterface
          &&
            parsed "ip netns exec ${lib.escapeRegex name} ip route add default via ${lib.escapeRegex (addressOf namespace.hostAddr)}"
            != [ ]
          && covers "ip rule add priority [0-9]+ from ([0-9./]+) table ${table}"
          && covers "ip route replace ([0-9./]+) dev ${lib.escapeRegex namespace.hostIface}( src ${lib.escapeRegex (addressOf namespace.hostAddr)})? table ${table}"
          &&
            parsed "ip route replace default via ${lib.escapeRegex gateway} dev ${lib.escapeRegex interface} table ${table}"
            != [ ]
          && lib.any (onLink: cidrContains (builtins.head onLink) gateway) (
            parsed "ip route replace ([0-9./]+) dev ${lib.escapeRegex interface} table ${table}"
          )
          && covers "iptables -t nat -A POSTROUTING -s ([0-9./]+) -o ${lib.escapeRegex interface} -j MASQUERADE"
          && lib.all (
            command:
            builtins.match ".* -o ([^ ]+) .*" command == null
            || builtins.match ".* -o ${lib.escapeRegex interface} .*" command != null
          ) commands
        )
      ) namespaces
    )
  ) hosts;
in
assert lib.assertMsg (lib.all (
  host: externalAuthServices configurations.${host}.config != [ ]
) hosts) "Every listed host must run a service that trusts Caddy's external authentication";
assert lib.assertMsg (orderingFailures == [ ])
  "Services trusting Caddy's external authentication need a protected route, a private namespace, and must start after nftables: ${toString orderingFailures}";
assert lib.assertMsg (egressFailures == [ ])
  "Namespaces with private egress must default through the host veth, source-route their address into their table, which routes back through the veth (from the host's veth address, if it names a source) and defaults via their gateway on-link on their egress interface (not ${managementInterface}), and be masqueraded only out that interface: ${toString egressFailures}";
pkgs.runCommand "home-dl-isolation"
  {
    nativeBuildInputs = [
      pkgs.jq
      pkgs.nftables
    ];
    NIX_REDIRECTS = "/etc/protocols=${pkgs.iana-etc}/etc/protocols:/etc/services=${pkgs.iana-etc}/etc/services";
    lkl = "${pkgs.libredirect}/lib/libredirect.so ${pkgs.lklWithFirewall.lib}/lib/liblkl-hijack.so";
    forwardDrops = builtins.toJSON forwardDrops;
    passAsFile = [ "forwardDrops" ];
  }
  ''
    jq -c '.[]' "$forwardDropsPath" | while read -r host; do
      name=$(jq -r .host <<<"$host")
      grep -vxF 'include "/run/nftables/deletions.nft"' "$(jq -r .ruleset <<<"$host")" > "$name.nft"
      printf 'include "%s"\nlist ruleset\n' "$PWD/$name.nft" | LD_PRELOAD="$lkl" nft -j -i > "$name.json"
      jq -c '.expected[]' <<<"$host" | while read -r expected; do
        if ! jq -e --argjson want "$expected" '
          def holds($v): if type == "object" and has("set") then .set | any(. == $v) else . == $v end;
          def iface: .match.op == "==" and .match.left == {meta: {key: "oifname"}} and (.match.right | holds($want.iface));
          def port: .match.op == "==" and .match.left == {payload: {protocol: "tcp", field: "dport"}} and (.match.right | holds($want.port));
          def verdict: has("accept") or has("drop") or has("reject") or has("jump") or has("goto") or has("return") or has("vmap");
          [.nftables[]] as $listed
          | [$listed[].rule | select(. != null)] as $rules
          | any(
              $listed[].chain | select(. != null and .type == "filter" and .hook == "forward" and (.family == "inet" or .family == "ip"));
              . as $chain
              | [$rules[] | select(.family == $chain.family and .table == $chain.table and .chain == $chain.name)] as $chainRules
              | any(range(0; $chainRules | length);
                  ($chainRules[.].expr) as $expr
                  | ([$expr[] | select(has("match"))] | (any(iface) and any(port) and all(iface or port)))
                  and any($expr[]; has("drop"))
                  and ([$chainRules[:.][].expr[] | select(verdict)] | length == 0)))
        ' "$name.json" > /dev/null; then
          echo "$name: $(jq -r .service <<<"$expected"): no forward-hook rule drops traffic to $(jq -r .iface <<<"$expected") port $(jq -r .port <<<"$expected") before any other verdict" >&2
          exit 1
        fi
      done
    done
    touch "$out"
  ''

{
  configurations,
  lib,
  pkgs,
  hosts ? [ "dewey" ],
}:
let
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
  droppedPorts =
    cfg:
    lib.concatMap
      (
        line:
        let
          ports = builtins.match ".*oifname .*dport [{]?([0-9, ]+)[}]?.*drop.*" line;
        in
        if ports == null then
          [ ]
        else
          builtins.filter (port: port != "") (
            lib.splitString "," (lib.replaceStrings [ " " ] [ "" ] (builtins.head ports))
          )
      )
      (
        lib.concatMap (table: lib.splitString "\n" table.content) (
          builtins.attrValues cfg.networking.nftables.tables
        )
      );
  upstreamPort = route: builtins.head (builtins.match ".*:([0-9]+)/?" route.upstream);
  isolationFailures = lib.concatMap (
    host:
    let
      cfg = configurations.${host}.config;
      unprotected = builtins.filter (
        name:
        let
          unit = cfg.systemd.services.${name};
          route = cfg.modules.services.caddy.protectedRoutes.${name} or null;
        in
        route == null
        || !(builtins.elem (upstreamPort route) (droppedPorts cfg))
        || !(builtins.elem "nftables.service" unit.requires)
        || !(builtins.elem "nftables.service" unit.after)
      ) (externalAuthServices cfg);
    in
    map (name: "${host}: ${name}") unprotected
  ) hosts;

  hasCommand =
    pattern: commands: lib.any (command: builtins.match ".*/bin/${pattern}" command != null) commands;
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
          inherit (namespace) egress;
          inherit (cfg.systemd.services."systemd-netns-private-access-${name}".serviceConfig) ExecStart;
          table = toString egress.routingTable;
          esc = lib.escapeRegex;
        in
        !(
          hasCommand "ip rule add( priority [0-9]+)? from ${esc egress.source} table ${table}" ExecStart
          && hasCommand "ip route replace default via ${esc egress.gateway} dev ${esc egress.interface} table ${table}" ExecStart
        )
      ) namespaces
    )
  ) hosts;
in
assert lib.assertMsg (lib.all (
  host: externalAuthServices configurations.${host}.config != [ ]
) hosts) "Every listed host must run a service that trusts Caddy's external authentication";
assert lib.assertMsg (isolationFailures == [ ])
  "Services trusting Caddy's external authentication need a protected route whose upstream port nftables drops, and must start after nftables: ${toString isolationFailures}";
assert lib.assertMsg (egressFailures == [ ])
  "Namespaces with private egress must source-route their subnet through the egress table's default route: ${toString egressFailures}";
pkgs.runCommand "home-dl-isolation" { } "touch $out"

{
  configurations,
  guestHosts,
  lib,
  pkgs,
}:
let
  placements = builtins.attrNames guestHosts;
  placementUsesSecretAwareOutput =
    guestName:
    let
      hostName = guestHosts.${guestName};
      guest = configurations.${guestName};
      attachedGuest = configurations.${hostName}.config.modules.microvm-host.guests.${guestName};
    in
    attachedGuest.networking.hostName == guest.config.networking.hostName
    && guest.config.modules.microvm-guest.host == hostName;
  placementHasMacvtapParents =
    guestName:
    let
      hostName = guestHosts.${guestName};
      host = configurations.${hostName}.config;
      attachedGuest = host.modules.microvm-host.guests.${guestName};
      macvtapParents = map (interface: interface.macvtap.link) (
        builtins.filter (interface: interface.type == "macvtap") attachedGuest.microvm.interfaces
      );
      hostNetdevNames = lib.mapAttrsToList (
        _: netdev: netdev.netdevConfig.Name
      ) host.systemd.network.netdevs;
    in
    lib.all (parent: builtins.elem parent hostNetdevNames) macvtapParents;
  placementHasMootNode =
    guestName:
    !(configurations.${guestName}.config.modules.microvm-guest.mootVm.enable or false)
    || (configurations.${guestHosts.${guestName}}.config.modules.microvm-host.mootNodes or { })
      ? ${guestName};
  interfaceNameFailures =
    guestName:
    let
      guest = configurations.${guestName}.config;
      interfaceMacs = map (interface: lib.toLower interface.mac) guest.microvm.interfaces;
      renames = lib.filterAttrs (
        _: link: link.linkConfig ? Name && link.matchConfig ? MACAddress
      ) guest.systemd.network.links;
      renamedMacs = lib.mapAttrsToList (_: link: lib.toLower link.matchConfig.MACAddress) renames;
      assignedNames = lib.mapAttrsToList (_: link: link.linkConfig.Name) renames;
      namesFor =
        mac:
        lib.mapAttrsToList (_: link: link.linkConfig.Name) (
          lib.filterAttrs (_: link: lib.toLower link.matchConfig.MACAddress == mac) renames
        );
      hostVlans = lib.listToAttrs (
        lib.mapAttrsToList (_: netdev: lib.nameValuePair netdev.netdevConfig.Name netdev.vlanConfig.Id) (
          lib.filterAttrs (
            _: netdev: netdev.netdevConfig.Kind or null == "vlan"
          ) configurations.${guestHosts.${guestName}}.config.systemd.network.netdevs
        )
      );
      vlanNetworks =
        vlan: builtins.attrNames (lib.filterAttrs (_: net: net.vlan or null == vlan) guest.site.net);
      misnamed = builtins.filter (
        interface:
        let
          mac = lib.toLower interface.mac;
          networks = vlanNetworks (hostVlans.${interface.macvtap.link} or null);
        in
        builtins.length networks != 1 || namesFor mac != networks
      ) (builtins.filter (interface: interface.type == "macvtap") guest.microvm.interfaces);
      nftablesNames =
        lib.concatMap
          (
            match:
            builtins.filter (name: name != "") (
              lib.splitString "," (lib.replaceStrings [ " " "\"" "{" "}" ] [ "" "" "" "" ] (builtins.head match))
            )
          )
          (
            builtins.filter builtins.isList (
              builtins.split "[io]ifname (\\{[^}]*}|\"[^\"]*\"|[A-Za-z0-9_.-]+)" (
                lib.concatMapStringsSep "\n" (table: table.content) (
                  builtins.attrValues guest.networking.nftables.tables
                )
              )
            )
          );
      referencedNames =
        nftablesNames
        ++ builtins.attrNames guest.networking.firewall.interfaces
        ++ guest.networking.nat.internalInterfaces
        ++ lib.optional (
          guest.networking.nat.externalInterface != null
        ) guest.networking.nat.externalInterface;
      unassigned = builtins.filter (
        name: guest.site.net ? ${name} && !(builtins.elem name assignedNames)
      ) (lib.unique referencedNames);
    in
    lib.optional (
      !lib.all (name: name < "99-default") (builtins.attrNames renames)
    ) "${guestName}: a rename sorts after 99-default.link"
    ++ lib.optional (
      !lib.all (mac: builtins.elem mac interfaceMacs) renamedMacs
    ) "${guestName}: a link renames a MAC that is not a guest interface"
    ++ lib.optional (
      !lib.all (mac: builtins.elem mac renamedMacs) interfaceMacs
    ) "${guestName}: a guest interface MAC has no rename"
    ++ map (
      name: "${guestName}: ${name} is referenced but no link names a guest interface ${name}"
    ) unassigned
    ++ map (
      interface:
      "${guestName}: ${interface.id} on ${interface.macvtap.link} is not named after that VLAN's site network"
    ) misnamed;
  interfaceFailures = lib.concatMap interfaceNameFailures placements;
in
assert lib.assertMsg (lib.all placementUsesSecretAwareOutput placements)
  "Every public guest placement must target the guest-declared host and use its secret-aware output";
assert lib.assertMsg (lib.all placementHasMacvtapParents placements)
  "Every guest MACVTAP parent must be generated on its host";
assert lib.assertMsg (lib.all placementHasMootNode placements)
  "Every Moot VM guest must have a tailnet node record on its host";
assert lib.assertMsg (interfaceFailures == [ ])
  "Every guest interface must be renamed by a link that matches its MAC before 99-default.link, to the site network of its host VLAN parent, which its firewall and NAT use: ${lib.concatStringsSep "; " interfaceFailures}";
pkgs.runCommand "check-guest-host-wiring" { } "touch $out"

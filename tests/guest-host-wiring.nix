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
  placementRenamesItsInterfaces =
    guestName:
    let
      guest = configurations.${guestName}.config;
      interfaceMacs = map (interface: lib.toLower interface.mac) guest.microvm.interfaces;
      renames = lib.filterAttrs (
        _: link: link.linkConfig ? Name && link.matchConfig ? MACAddress
      ) guest.systemd.network.links;
      renamedMacs = lib.mapAttrsToList (_: link: lib.toLower link.matchConfig.MACAddress) renames;
    in
    lib.all (name: name < "99-default") (builtins.attrNames renames)
    && lib.all (mac: builtins.elem mac interfaceMacs) renamedMacs
    && lib.all (mac: builtins.elem mac renamedMacs) interfaceMacs;
in
assert lib.assertMsg (lib.all placementUsesSecretAwareOutput placements)
  "Every public guest placement must target the guest-declared host and use its secret-aware output";
assert lib.assertMsg (lib.all placementHasMacvtapParents placements)
  "Every guest MACVTAP parent must be generated on its host";
assert lib.assertMsg (lib.all placementHasMootNode placements)
  "Every Moot VM guest must have a tailnet node record on its host";
assert lib.assertMsg (lib.all placementRenamesItsInterfaces placements)
  "Every guest interface must be renamed by a link that matches its MAC before 99-default.link: ${
    toString (builtins.filter (guestName: !(placementRenamesItsInterfaces guestName)) placements)
  }";
pkgs.runCommand "check-guest-host-wiring" { } "touch $out"

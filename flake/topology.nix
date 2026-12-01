{ lib, nix-topology }:
{
  pkgs,
  configurations,
  fleet,
  site,
}:
let
  hostConfigurations = lib.filterAttrs (name: _: fleet.hosts ? ${name}) configurations;

  evaluatedNodes = lib.mergeAttrsList (
    lib.mapAttrsToList (_: cfg: cfg.config.topology.nodes) hostConfigurations
  );

  siteAddresses =
    net:
    lib.concatLists (lib.attrValues site.net.${net}.hosts4)
    ++ map (reservation: reservation.ip-address) site.net.${net}.dhcp.reservations;
  netOfAddress =
    address:
    lib.findFirst (net: builtins.elem address (siteAddresses net)) null (lib.attrNames site.net);
  isSiteBridge =
    node: interface:
    site.net ? ${interface} && (site.hosts.${node}.interfaces.${interface}.type or null) == "bridge";
  netOfInterface =
    node: interface:
    lib.findFirst (net: net != null) (if isSiteBridge node interface.id then interface.id else null) (
      map netOfAddress interface.addresses
    );

  interfaceNetworks = lib.mapAttrs (node: value: {
    interfaces = lib.mapAttrs (_: network: { network = lib.mkDefault network; }) (
      lib.filterAttrs (_: network: network != null) (
        lib.mapAttrs (_: netOfInterface node) value.interfaces
      )
    );
  }) evaluatedNodes;

  networks = lib.mapAttrs (net: value: {
    name = "${net} (${if value.vlan == null then "untagged" else "VLAN ${toString value.vlan}"})";
    cidrv4 = value.subnet4;
  }) site.net;

  describe = parts: lib.concatStringsSep ", " (lib.filter (part: part != null) parts);

  addressInterface =
    address:
    lib.optionalAttrs (address != null) {
      ${address.net} = {
        addresses = [ address.ipv4 ];
        network = address.net;
      };
    };

  hosts = lib.mapAttrs (
    _: host:
    {
      hardware.info = describe [
        host.purpose
        host.board
      ];
    }
    // lib.optionalAttrs (!host.managed) {
      deviceType = "device";
      interfaces = addressInterface host.address;
    }
  ) (lib.filterAttrs (name: host: evaluatedNodes ? ${name} || !host.managed) fleet.hosts);

  guests = lib.listToAttrs (
    map (
      guest:
      lib.nameValuePair guest.name {
        deviceType = if guest.managed then "nixos" else "device";
        guestType = guest.type;
        parent = guest.host;
        hardware.info = describe [
          guest.purpose
          guest.type
        ];
        interfaces = addressInterface guest.address;
      }
    ) (lib.filter (guest: !(evaluatedNodes ? ${guest.name})) fleet.guests)
  );
in
import nix-topology {
  pkgs = pkgs.extend nix-topology.overlays.default;
  modules = [
    {
      nixosConfigurations = hostConfigurations;
      inherit networks;
      nodes = lib.mkMerge [
        interfaceNetworks
        hosts
        guests
      ];
    }
  ];
}

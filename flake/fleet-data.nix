{ lib }:
{
  inventory,
  configurations,
  site,
}:
let
  facts =
    name:
    configurations.${name}.config.fleet.facts or {
      homeOps = false;
      guests = [ ];
      services = {
        modules = [ ];
        stock = [ ];
      };
    };

  netPreference = [
    "prim"
    "mgmt"
    "svc"
    "data"
  ];
  netOrder =
    lib.filter (net: site.net ? ${net}) netPreference
    ++ lib.subtractLists netPreference (lib.attrNames site.net);
  address =
    entry:
    let
      name = inventory.${entry}.siteHostname or entry;
    in
    lib.findFirst (_: true) null (
      lib.concatMap (
        net:
        let
          inherit (site.net.${net}) hosts4 dhcp;
          reserved = lib.filter (reservation: reservation.hostname == name) dhcp.reservations;
        in
        map (ipv4: {
          inherit net ipv4;
          interface = inventory.${entry}.siteInterface or null;
        }) (hosts4.${name} or [ ] ++ map (reservation: reservation.ip-address) reserved)
      ) netOrder
    );

  nixGuests = lib.concatMap (
    host:
    map (guest: {
      inherit (guest) name type;
      inherit host;
      os = "nixos";
      managed = true;
      purpose = null;
    }) (facts host).guests
  ) (lib.attrNames inventory);

  inventoryGuests = lib.mapAttrsToList (name: guest: {
    inherit name;
    host = guest.parent;
    type = guest.hypervisor;
    inherit (guest) os managed purpose;
  }) (lib.filterAttrs (_: host: host ? parent) inventory);
in
{
  hosts = lib.mapAttrs (
    name: host:
    host
    // {
      inherit (facts name) homeOps;
      address = address name;
    }
  ) (lib.filterAttrs (_: host: !(host ? parent)) inventory);

  guests = map (guest: guest // { address = address guest.name; }) (
    lib.sortOn (guest: "${guest.host} ${guest.name}") (nixGuests ++ inventoryGuests)
  );

  services = lib.mapAttrs (name: _: (facts name).services) configurations;
}

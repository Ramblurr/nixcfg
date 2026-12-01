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

  cabling = import ../site/cabling.nix;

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

  guestPurpose =
    host: guest:
    let
      microvm = guest.type == "microvm";
      purpose = if microvm then configurations.${guest.name}.config.fleet.purpose else guest.purpose;
      option = if microvm then "fleet.purpose" else "containers.${guest.name}.fleet.purpose";
    in
    if purpose != null then
      purpose
    else
      throw "fleet: guest ${guest.name} on ${host} has no purpose; set ${option}";

  nixGuests = lib.concatMap (
    host:
    map (guest: {
      inherit (guest) name type;
      inherit host;
      os = "nixos";
      managed = true;
      purpose = guestPurpose host guest;
    }) (facts host).guests
  ) (lib.attrNames inventory);

  unknownNets = lib.unique (
    lib.filter (net: !(site.net ? ${net})) (
      lib.concatMap (switch: lib.catAttrs "native" (lib.attrValues switch.ports)) (lib.attrValues cabling)
    )
  );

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

  networks = lib.mapAttrs (_: net: {
    inherit (net) vlan subnet4 domainName;
    addresses = lib.zipAttrsWith (_: ips: lib.unique (lib.concatLists ips)) (
      [ net.hosts4 ]
      ++ map (reservation: {
        ${reservation.hostname} = [ reservation.ip-address ];
      }) net.dhcp.reservations
    );
  }) site.net;

  cabling =
    if unknownNets == [ ] then
      cabling
    else
      throw "fleet: site/cabling.nix names unknown site networks: ${lib.concatStringsSep ", " unknownNets}";
}

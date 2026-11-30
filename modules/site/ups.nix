{ lib, ... }:
let
  inherit (lib) mkOption types;
in
{
  options.site.ups = {
    name = mkOption {
      type = types.str;
      description = "NUT name of the UPS that the server shares with its clients.";
    };
    server = mkOption {
      type = types.str;
      description = "Host that drives the UPS and serves it to the clients over the mgmt network.";
    };
    clients = mkOption {
      type = types.attrsOf (types.nullOr types.ints.positive);
      default = { };
      description = ''
        Hosts powered by the UPS, mapped to the minutes on battery after which each powers
        itself off. A null entry stays up until the server signals forced shutdown.
      '';
    };
  };
}

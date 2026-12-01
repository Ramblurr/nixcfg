{
  config,
  inputs,
  lib,
  ...
}:
let
  inherit (config.fleet.facts) services;

  stockServiceOf = {
    atuin-sync = "atuin";
    immich-worker = "immich";
    influxdb = "influxdb2";
    mariadb = "mysql";
  };

  registryPaths = lib.catAttrs "path" (
    lib.catAttrs "nixos" (lib.attrValues config.topology.serviceRegistry)
  );
  inRegistry = path: builtins.elem path registryPaths;

  moduleInRegistry =
    module:
    let
      service = stockServiceOf.${module} or module;
    in
    inRegistry "services.${service}" && config.services.${service}.enable or false;

  stockInRegistry =
    service: inRegistry (lib.concatStringsSep "." (lib.init (lib.splitString "." service.path)));

  caddy = config.modules.services.caddy or { };
  routes = caddy.routes or { } // caddy.protectedRoutes or { };

  moduleServices =
    lib.genAttrs (lib.filter (module: !moduleInRegistry module) services.modules)
      (name: {
        inherit name;
        info = lib.mkIf (routes ? ${name}) "https://${routes.${name}.publicHost}";
      });

  stockServices = lib.listToAttrs (
    map (service: lib.nameValuePair service.name { inherit (service) name; }) (
      lib.filter (
        service: builtins.elem service.name services.stock && !stockInRegistry service
      ) config.fleet.stockServices
    )
  );
in
{
  imports = [
    inputs.nix-topology.nixosModules.default
    ./microvm.nix
  ];

  topology.extractors.microvm.enable = false;

  topology.self.services =
    moduleServices
    // stockServices
    // lib.optionalAttrs config.services.openssh.enable { openssh.hidden = true; };
}

{ self, inputs, ... }:
{
  flake =
    { config, lib, ... }:
    let
      hostHelpers = import ./nixos.nix {
        inherit
          self
          inputs
          lib
          config
          ;
      };
      mkDnsTerranix = import ../terranix/dns/package.nix;
      mkGarageTerranix = import ../terranix/garage/package.nix;
      inherit (hostHelpers)
        mkHost
        mkGuest
        mkHosts
        mkGuests
        ;

      hostInventory = import ../hosts/inventory.nix;
      # Executable additions stay out of the public, JSON-serialisable inventory.
      hostExtras = {
        debord = {
          hostExtraModules = [ inputs.nad-api.nixosModules.default ];
          hostOverlays = [ inputs.nad-api.overlays.default ];
        };
        mootforge.hostExtraModules = [ inputs.nixbot.nixosModules.nixbot ];
        addams.hostExtraModules = [
          inputs.nixos-nftables-firewall.nixosModules.default
        ];
        quine = {
          hostExtraModules = [
            inputs.automatic-ripping-machine.nixosModules.default
            inputs.paseo.nixosModules.default
          ];
        };
        octoprint.hostOverlays = [ (import ../overlays/rpi4.nix) ];
        wyoming-satellite-bedroom.hostOverlays = [ (import ../overlays/rpi4.nix) ];
      };
      builtInventory = lib.filterAttrs (_: host: host.managed && host.role != "inactive") hostInventory;
      hosts =
        assert lib.assertMsg (lib.all (name: builtInventory ? ${name}) (
          builtins.attrNames hostExtras
        )) "Host additions must have a managed, active public inventory entry";
        lib.mapAttrs (
          name: host:
          (hostExtras.${name} or { })
          // {
            inherit (host) system isRpi;
            isStable =
              {
                stable = true;
                unstable = false;
              }
              .${host.channel};
          }
        ) builtInventory;
      guestNames = builtins.attrNames (
        lib.filterAttrs (_: type: type == "directory") (builtins.readDir ../guests)
      );
      guests = (lib.genAttrs guestNames (_name: { })) // {
        # set guest overrides
        # hello-world = { system ...};
      };
      guestHosts = {
        immich-home = "dewey";
        opencloud-home = "dewey";
        ward = "debord";
        anvil = "mootforge";
        cinder = "mootforge";
      }
      // lib.genAttrs (import ../config/moot-wrights.nix) (_: "thingstead");
    in
    {
      lib.nixcfg = {
        inherit
          hosts
          hostInventory
          guests
          guestHosts
          mkHost
          mkGuest
          mkHosts
          mkGuests
          mkDnsTerranix
          mkGarageTerranix
          ;
        fleetData = import ./fleet-data.nix { inherit lib; };
        renderFleetMap = import ./fleet-map.nix { inherit lib; };
        fleetTopology = import ./topology.nix {
          inherit lib;
          inherit (inputs) nix-topology;
        };
      };

      # Do not export public nixosConfigurations from this flake.
      # The host modules intentionally depend on evaluation-time repo.secretFiles
      # supplied by ramblurr/nixcfg-private.  Keeping the concrete NixOS systems out of
      # the public flake output lets `nix flake show` inspect this flake without
      # trying to evaluate missing private site/global secrets.  Consumers that
      # have those secrets should build hosts via lib.nixcfg.mkHost/mkHosts; see
      # ramblurr/nixcfg-private/flake.nix's mkPrivateHost wrapper.
      nixosConfigurations = { };
    };
}

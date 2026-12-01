{
  inputs,
  self,
  lib,
  ...
}:

let

  defaultModules = [
    (import ../modules/default.nix)
    (import ../modules/quadlet-nix.nix inputs)
    inputs.impermanence.nixosModules.impermanence
    inputs.sops-nix.nixosModules.sops
    inputs.microvm.nixosModules.host
    inputs.determinate.nixosModules.default
    inputs.vpn-confinement.nixosModules.default
  ];
  unstableDefaultModules = [
    inputs.disko-unstable.nixosModules.disko
    (import ../modules-unstable/default.nix)
  ];
  stableDefaultModules = [ inputs.disko-stable.nixosModules.disko ];

  defaultOverlays = [
    inputs.emacs-tramp-rpc.overlays.default
    inputs.nixos-extra-modules.overlays.default
    (import ../lib inputs)
    (import ../overlays/last-known-good.nix)
    (import ../overlays/nixpkgs-mine-packages.nix inputs)
    (import ../overlays/overrides.nix)
  ]
  ++ (import ../pkgs/default.nix inputs);

  mkPkgs =
    {
      system,
      flake,
      overlays ? [ ],
    }:
    import flake {
      inherit system overlays;
      config = {
        #allowAliases = false;
        allowUnfree = true;
        permittedInsecurePackages = [
          "libsoup-2.74.3"
          "olm-3.2.16"
        ];
      };
    };

  sharedPkgs = lib.genAttrs [ "nixpkgs" "nixpkgs-stable" ] (
    channel:
    lib.genAttrs lib.systems.flakeExposed (
      system:
      mkPkgs {
        inherit system;
        flake = inputs.${channel};
        overlays = defaultOverlays;
      }
    )
  );

  mkHost =
    name:
    {
      isStable ? false,
      isRpi ? false,
      system ? "x86_64-linux",
      hostPath ? ../hosts/${name},
      hostExtraModules ? [ ],
      hostOverlays ? [ ],
      enableDefaultModules ? true,
      nodes ? { },
    }:
    let
      actual-nixpkgs = if isStable then inputs.nixpkgs-stable else inputs.nixpkgs;
      actual-home-manager = if isStable then inputs.home-manager-stable else inputs.home-manager;
      pkgsFrom =
        channel:
        if hostOverlays == [ ] then
          sharedPkgs.${channel}.${system}
        else
          mkPkgs {
            inherit system;
            flake = inputs.${channel};
            overlays = hostOverlays ++ defaultOverlays;
          };
      nixpkgs' = pkgsFrom (if isStable then "nixpkgs-stable" else "nixpkgs");
      nixpkgs-unstable = if isStable then pkgsFrom "nixpkgs" else nixpkgs';
    in
    actual-nixpkgs.lib.nixosSystem {
      modules = [
        #inputs.nixpkgs.nixosModules.readOnlyPkgs
        {
          nixpkgs.hostPlatform = system;
          node.secretsDir = hostPath + "/secrets";
          node.name = name;
          nixpkgs.pkgs = nixpkgs';
        }
        hostPath
        actual-home-manager.nixosModules.home-manager
      ]
      ++ lib.optionals enableDefaultModules defaultModules
      ++ lib.optionals isStable stableDefaultModules
      ++ lib.optionals (!isStable) unstableDefaultModules
      ++ hostExtraModules;

      specialArgs = {
        inherit inputs self;
        inherit nodes;
        inherit actual-nixpkgs;
        unstable = nixpkgs-unstable;
        inherit (nixpkgs') lib;
        hostName = name;
      }
      // lib.optionalAttrs isRpi {
        inherit (inputs) nixos-raspberrypi;
      };
    };

  mkGuest =
    name:
    {
      system ? "x86_64-linux",
      hostPath ? ../guests/${name},
      extraModules ? [ ],
    }:
    let
      pkgs = sharedPkgs.nixpkgs.${system};
    in
    inputs.nixpkgs.lib.nixosSystem {
      specialArgs = {
        # Use the correct instance lib that has our overlays
        inherit (pkgs) lib;
        nodes = { };
        inherit inputs;
        inherit (inputs) nixpkgs;
      };
      modules = [
        inputs.home-manager.nixosModules.home-manager
        inputs.microvm.nixosModules.microvm
        inputs.impermanence.nixosModules.impermanence
        inputs.sops-nix.nixosModules.sops
        ../config/guests.nix
        ../modules/fleet.nix
        ../modules/shell/zsh
        ../modules/shell/atuin.nix
        {
          nixpkgs.pkgs = pkgs;
          nixpkgs.hostPlatform = system;
          node.secretsDir = hostPath + "/secrets";
          sops.defaultSopsFile = hostPath + "/secrets.sops.yaml";
          node.name = name;
          modules.microvm-guest.enable = true;
        }
        hostPath
      ]
      ++ extraModules;
    };

  mkMkHosts =
    fn: hosts:
    lib.genAttrs (builtins.attrNames hosts) (hostName: fn hostName (builtins.getAttr hostName hosts));
in
{
  inherit mkHost mkGuest;
  mkHosts =
    hosts:
    let
      nodes = lib.genAttrs (builtins.attrNames hosts) (
        hostName: mkHost hostName ((builtins.getAttr hostName hosts) // { inherit nodes; })
      );
    in
    nodes;
  mkGuests = mkMkHosts mkGuest;
}

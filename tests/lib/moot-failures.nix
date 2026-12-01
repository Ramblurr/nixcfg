{ pkgs }:
let
  inherit (pkgs) lib;
  failures =
    modules:
    let
      evaluated = lib.evalModules {
        modules = [
          "${pkgs.path}/nixos/modules/misc/assertions.nix"
          {
            _module.freeformType = lib.types.lazyAttrsOf lib.types.anything;
            _module.args.pkgs = pkgs;
          }
        ]
        ++ modules;
      };
    in
    map (a: a.message) (lib.filter (a: !a.assertion) evaluated.config.assertions);
in
{
  host =
    {
      nodes,
      guests,
    }:
    failures [
      ../../modules/microvm-host/moot-nodes.nix
      {
        options.modules.microvm-host = {
          enable = lib.mkEnableOption "the MicroVM host";
          guests = lib.mkOption { type = lib.types.attrsOf lib.types.raw; };
        };
        config.modules.microvm-host = {
          enable = true;
          mootNodeUplinks = [ "eth1" ];
          mootNodes = nodes;
          inherit guests;
        };
      }
    ];

  guest =
    network:
    failures [
      ../../modules/microvm-guest/moot-vm.nix
      {
        options.modules = {
          users.enable = lib.mkOption { };
          microvm-guest = {
            autoNetSetup.enable = lib.mkOption { };
            nixStoreBackend = lib.mkOption { };
            writableStoreOverlay.zvolSize = lib.mkOption { };
            vsockOnlySsh = lib.mkOption { };
          };
        };
        config.modules.microvm-guest.mootVm = {
          enable = true;
          inherit network;
        };
      }
    ];
}

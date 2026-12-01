{ inputs, ... }:
{
  imports = [
    inputs.nix-topology.nixosModules.default
    ./microvm.nix
  ];

  topology.extractors.microvm.enable = false;
}

{ lib, ... }:
{
  imports = [
    (import ../moot-stead.nix {
      vcpu = 2;
      mem = 6144;
      zvolSize = 65536;
    })
  ];
  fleet.purpose = "Moot stead for household operations";
  modules.microvm-guest.mootWright.homeAssistant = {
    enable = true;
    frontHostKey = lib.fileContents ../../config/ssh/moot-ha-node-host.pub;
  };
}

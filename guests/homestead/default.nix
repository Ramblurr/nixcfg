{ config, lib, ... }:
let
  inherit (config.repo.secrets.global.domain) home tailnet;
  inherit (import ../../config/moot-lan.nix) nodes;
in
{
  imports = [
    (import ../moot-stead.nix {
      vcpu = 2;
      mem = 20480;
      zvolSize = 65536;
    })
  ];
  fleet.purpose = "Moot stead for household operations";
  modules.microvm-guest.mootWright.enableBaseWright = false;
  modules.microvm-guest.mootWright.homeAssistant = {
    enable = true;
    frontHostKey = lib.fileContents ../../config/ssh/moot-ha-node-host.pub;
  };
  programs.git.config.url."https://${nodes.homeGit}.${tailnet}/".insteadOf = "https://git.${home}/";
}

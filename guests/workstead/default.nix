{ config, ... }:
let
  inherit (config.repo.secrets.global.domain) home tailnet;
  inherit (import ../../config/moot-lan.nix) nodes;
in
{
  imports = [
    (import ../moot-stead.nix {
      vcpu = 4;
      mem = 12288;
      zvolSize = 131072;
      builder = "anvil";
    })
  ];
  fleet.purpose = "Moot stead for software work";
  modules.microvm-guest.mootWright.identity.gitEmail = config.repo.secrets.global.email.work;
  programs.git.config.url."https://${nodes.homeGit}.${tailnet}/".insteadOf = "https://git.${home}/";
  modules.microvm-guest.mootWright.devTools.enable = true;
  microvm.cloud-hypervisor.extraArgs = [
    "--cpus"
    "nested=on"
  ];
  boot.kernelModules = [ "kvm-intel" ];
  users.users.workstead.extraGroups = [ "kvm" ];
}

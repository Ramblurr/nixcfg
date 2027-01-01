{ config, pkgs, ... }:
let
  inherit (config.repo.secrets.global.domain) home tailnet;
  inherit (import ../../config/moot-lan.nix) nodes;
  githubBrokerName = "BRK_PAV3JLU5";
in
{
  imports = [
    (import ../moot-stead.nix {
      vcpu = 8;
      mem = 24576;
      zvolSize = 131072;
      builder = "anvil";
    })
  ];
  fleet.purpose = "Moot stead for software work";
  modules.microvm-guest.mootWright.identity.gitEmail = config.repo.secrets.global.email.work;
  programs.git.config.url."https://${nodes.homeGit}.${tailnet}/".insteadOf = "https://git.${home}/";
  modules.microvm-guest.mootWright.brokerCredentials.GH_TOKEN = githubBrokerName;
  programs.git.config.credential."https://github.com".helper =
    "!${pkgs.gh}/bin/gh auth git-credential";
  modules.microvm-guest.mootWright.devTools.enable = true;
  modules.dev.aven = {
    enable = true;
    user = "workstead";
  };
  microvm.cloud-hypervisor.extraArgs = [
    "--cpus"
    "nested=on"
  ];
  boot.kernelModules = [ "kvm-intel" ];
  users.users.workstead.extraGroups = [ "kvm" ];
}

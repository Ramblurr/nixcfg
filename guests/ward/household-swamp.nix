{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  inherit (config.repo.secrets.global.domain) tailnet;
  share = config.modules.microvm-guest.hostSecrets.mountPoint;
in
{
  imports = [
    ../../modules/services/onepassword-systemd-credentials.nix
    ../../modules/services/moot-lan-fronts.nix
    ../../modules/services/household-swamp.nix
  ];

  modules.services.household-swamp = {
    secretsDir = "/var/lib/household-swamp-secrets";
    connectTokenFile = "${share}/household-swamp-op-connect-token";
    hostSecrets = share;
    memoryPeer = "${nodes.hindsight}.${tailnet}";
    limits = {
      MemoryMax = "1280M";
      CPUQuota = "150%";
    };
  };

}

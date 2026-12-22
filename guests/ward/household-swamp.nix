{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  inherit (config.repo.secrets.global.domain) tailnet;
  swamp = config.modules.services.household-swamp;
  share = config.modules.microvm-guest.optionalHostSecrets.mountPoint;
in
{
  imports = [
    ../../modules/services/onepassword-systemd-credentials.nix
    ../../modules/services/moot-lan-fronts.nix
    ../../modules/services/household-swamp.nix
  ];

  modules.microvm-guest.optionalHostSecrets.enable = swamp.host == config.networking.hostName;

  modules.services.household-swamp = {
    secretsDir = "/var/lib/household-swamp-secrets";
    hostSecrets = share;
    memoryPeer = "${nodes.hindsight}.${tailnet}";
    limits = {
      MemoryMax = "1280M";
      CPUQuota = "150%";
    };
  };

}

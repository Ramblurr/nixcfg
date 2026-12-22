{ config, lib, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  inherit (config.repo.secrets.global.domain) tailnet;
  swamp = config.modules.services.household-swamp;
  share = config.modules.microvm-guest.optionalHostSecrets.mountPoint;
  inherit (config.site) net;
  ingress =
    map
      (network: {
        address = lib.head net.${network}.hosts4.dewey;
        port = 443;
      })
      [
        "mgmt"
        "prim"
        "svc"
      ];
  connect = {
    address = lib.head net.mgmt.hosts4.onepassword-connect;
    inherit (import ../../configs/home-ops/onepassword-connect-tls.nix) port;
  };
  labelPrinter = {
    address = lib.head net.prim.hosts4.debord;
    port = 8000;
  };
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
    lan = {
      resolver = lib.head net.svc.hosts4.${net.svc.dhcp.router};
      server = [
        connect
        labelPrinter
      ]
      ++ ingress;
      sync = ingress;
    };
  };

}

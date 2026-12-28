{
  config,
  lib,
  ...
}:
let
  inherit (config.site.net) svc;
  inherit (config.repo.secrets.global.domain) tailnet;
  address = lib.head svc.hosts4.ward;
  svcDns = lib.head svc.hosts4.${svc.dhcp.router};
  connectUrl = (import ../../configs/home-ops/onepassword-connect-tls.nix).tailnetUrl tailnet;
  mootConnectToken = "/run/host-secrets/moot-op-connect-token";
  cliproxyEnabled = config.modules.services.cliproxy-api.enable;
  brokerEnabled = config.modules.services.ts-broker.enable;
  swampPlaced = config.modules.services.household-swamp.host == config.networking.hostName;
  egressStatic =
    config.modules.services.ts-egress.enable && config.modules.services.ts-egress.connector.enable;
in
{
  imports = [
    ../../modules/services/ts-egress.nix
    ../../modules/services/ts-broker.nix
    ../../modules/services/cliproxy-api.nix
    ./cliproxy-api.nix
    ./household-swamp.nix
  ];

  system.stateVersion = "26.05";
  fleet.purpose = "Moot egress, tailnet broker and LLM proxy (ts-egress, ts-broker, CLIProxyAPI)";

  modules.microvm-guest = {
    host = "debord";
    hostFQDN = "debord.${config.site.net.mgmt.domainName}";
    nixStoreBackend = "blk";
    mounts = [ "var/lib" ];
    hostSecrets = {
      enable = true;
      services = [
        "ts-egress"
        "ts-broker"
        "cliproxy-api"
      ];
    };
  };
  microvm = {
    vcpu = 2;
    mem = 2048;
  };

  modules.users.enable = lib.mkForce false;
  modules.microvm-guest.vsockOnlySsh = true;
  security.sudo.enable = false;
  users = {
    allowNoPasswordLogin = true;
    users = lib.mkMerge [
      (lib.mkIf cliproxyEnabled {
        cliproxyapi.uid = 999;
      })
      (lib.mkIf brokerEnabled {
        ts-broker.uid = 995;
      })
      (lib.mkIf swampPlaced {
        household-swamp.uid = 953;
        household-swamp-sync.uid = 954;
        moot-swamp.uid = 956;
      })
      (lib.mkIf egressStatic {
        ts-egress.uid = 957;
      })
    ];
    groups = lib.mkMerge [
      (lib.mkIf cliproxyEnabled {
        cliproxyapi.gid = 999;
      })
      (lib.mkIf brokerEnabled {
        ts-broker.gid = 993;
        ts-broker-clients.gid = 992;
      })
      (lib.mkIf swampPlaced {
        household-swamp.gid = 953;
        household-swamp-sync.gid = 954;
        moot-swamp.gid = 956;
      })
      (lib.mkIf egressStatic {
        ts-egress.gid = 957;
      })
    ];
  };

  modules.services.ts-egress = {
    enable = true;
    hostname = "ward";
    tag = "tag:moot-egress";
    dnsUpstream = "${svcDns}:53";
    selfAddresses = [ address ];
    helper = {
      inherit address;
      interface = "svc";
      allowFrom = [ svc.subnet4 ];
    };
    ca.enable = true;
    onepassword = {
      url = connectUrl;
      tokenFile = mootConnectToken;
    };
    broker.socket = "/run/ts-broker/decide.sock";
  };

  modules.services.ts-broker = {
    enable = true;
    hostname = "moot-broker";
    inherit (import ../../config/moot-broker-members.nix) members admins;
    onepassword = {
      url = connectUrl;
      tokenFile = mootConnectToken;
    };
  };

  modules.services.cliproxy-api = {
    enable = true;
    wireguardPort = 41642;
  };
}

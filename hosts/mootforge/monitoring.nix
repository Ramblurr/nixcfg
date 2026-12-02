{ config, lib, ... }:
let
  debordMgmtAddress = builtins.head config.site.net.mgmt.hosts4.debord;
  hostMgmtAddress = builtins.head config.site.net.mgmt.hosts4.${config.networking.hostName};
  exporters = [
    "node"
    "smartctl"
    "zfs"
  ];
in
{
  modules.telemetry = {
    prometheus-node-exporter.enable = true;
    prometheus-smartctl-exporter.enable = true;
    prometheus-zfs-exporter.enable = true;
    smartd.enable = true;
  };

  services.prometheus.exporters = lib.genAttrs exporters (name: {
    listenAddress = hostMgmtAddress;
    firewallRules = ''
      iifname "mgmt" ip saddr ${debordMgmtAddress}/32 ip daddr ${hostMgmtAddress} tcp dport ${
        toString config.services.prometheus.exporters.${name}.port
      } accept comment "${name}-exporter for Debord"
    '';
  });

  systemd.services = lib.genAttrs (map (name: "prometheus-${name}-exporter") exporters) (_: {
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    startLimitIntervalSec = 0;
    serviceConfig.RestartSec = 10;
  });
}

{
  config,
  lib,
  ...
}:
let
  cfg = config.modules.telemetry.prometheus-node-exporter;
in
{
  options.modules.telemetry.prometheus-node-exporter = {
    enable = lib.mkEnableOption "prometheus-node-exporter";
    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Open the exporter port on every interface. Hosts scraped over Tailscale
        set this to false: tailscale0 is a trusted interface and the tailnet
        policy decides who reaches the port.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    services.prometheus.exporters.node = {
      enable = true;
      inherit (cfg) openFirewall;
      enabledCollectors = [ "systemd" ];
      disabledCollectors = [ "textfile" ];
    };
  };
}

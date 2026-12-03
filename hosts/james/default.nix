{
  config,
  lib,
  ...
}:
let
  inherit (config.networking) hostName;
  inherit (config.modules.users.primaryUser) username;
in
{
  imports = [
    ./disk-config.nix
    ./hardware.nix
    ./users.nix
    ../../config/offsite.nix
    ../../config/hetzner-cloud-ccx.nix
    ./ingress-haproxy.nix
    ./caddy.nix
    ./web.nix
    ./web/hook.nix
    ./web/work.nix
    ./web/work-docs.nix
    ./goaccess.nix
    ./crowdsec.nix
    ./pocket-id.nix
  ];
  system.stateVersion = "24.11";
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  sops.defaultSopsFile = ./secrets.sops.yaml;
  sops.secrets.gatus-heartbeat-token = { };
  sops.templates.gatus-heartbeat-env.content = ''
    GATUS_EXTERNAL_TOKEN=${config.sops.placeholder.gatus-heartbeat-token}
  '';
  site.gatus.heartbeatToken.environmentFile = config.sops.templates.gatus-heartbeat-env.path;
  time.timeZone = "Europe/Berlin";

  networking.hostId = lib.my.generateHostId hostName;
  networking.firewall.enable = false;

  modules = {
    motd = {
      enable = true;
      disks = [
        "/"
        "/nix"
        "/persist"
        "/boot"
      ];
      units = [
        config.systemd.services.haproxy.name
        config.systemd.services.caddy.name
        config.systemd.services.crowdsec.name
        config.systemd.timers.goaccess-report.name
      ];
    };
    shell = {
      htop.enable = true;
      tmux.enable = true;
      zsh.enable = true;
    };
    services = {
      sshd.enable = true;
    };
    editors = {
      vim.enable = true;
    };
    impermanence.enable = true;
    vpn.tailscale = {
      enable = true;
      exitNode = {
        enable = true;
        networkDev = "enp1s0";
      };
    };
    boot.zfs = {
      enable = false;
      encrypted = false;
      rootPool = "rpool";
      scrubPools = [ "rpool" ];
      extraPools = [ ];
      autoSnapshot.enable = false;
    };
    zfs.datasets.enable = true;
    telemetry.prometheus-node-exporter = {
      enable = true;
      openFirewall = false;
    };
    security.default.enable = true;
    users.enable = true;
    users.headless.enable = true;
    users.primaryUser.extraGroups = [
      "wheel"
    ];
  };

  services.prometheus.exporters.node.listenAddress = "100.93.35.127";
  systemd.services.prometheus-node-exporter = {
    after = [ "tailscaled.service" ];
    wants = [ "tailscaled.service" ];
    startLimitIntervalSec = 0;
    serviceConfig.RestartSec = "5s";
  };

  environment.persistence."/persist" = {
    hideMounts = true;
    directories = [
      "/etc/nixos"
      "/var/lib/nixos"
      "/var/lib/systemd/coredump"
      "/var/log"
    ];
    files = [ ];
  };

  boot.initrd.systemd.services.rollback = {
    description = "Rollback ZFS datasets to a pristine state";
    requiredBy = [ "sysroot.mount" ];
    requires = [ "zfs-import-rpool.service" ];
    after = [ "zfs-import-rpool.service" ];
    before = [ "sysroot.mount" ];
    path = [ config.boot.zfs.package ];
    unitConfig.DefaultDependencies = "no";
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      zfs rollback -r rpool/local/root@blank && echo "rollback complete"
    '';
  };

  systemd.tmpfiles.rules = [
    "d /persist/home/${username} 700 ${username} ${username}"
    "d /persist/home/${username}/.config 0775 ${username} ${username}  -"
    "d /persist/home/${username}/.local 755 ${username} ${username}"
    "d /persist/home/${username}/.local/state 755 ${username} ${username}"
    "d /persist/home/${username}/.local/state/zsh 755 ${username} ${username}"
  ];

}

{
  config,
  pkgs,
  ...
}:

{
  imports = [
    ./disk-config.nix
    ./hardware.nix
    ./networking.nix
    ./matrix.nix
    ./ingress.nix
    ./llm.nix
    ./moot.nix
    ../../config
    ../../config/zrepl.nix
  ];

  system.stateVersion = "26.05";
  networking.hostName = "thingstead";
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  # ZFS pools record this hostid; changing it blocks the next import.
  networking.hostId = "350d17ed";
  repo.secretFiles.home-ops = ../../secrets/home-ops.nix;
  sops.defaultSopsFile = ./secrets.sops.yaml;
  site.gatus.heartbeatToken = {
    gatusEnvironmentVariable = "GATUS_THINGSTEAD_EXTERNAL_TOKEN";
    onepasswordReference = "op://thingstead/gatus/external_endpoint_token";
  };
  documentation.enable = false;

  networking.firewall.interfaces.mgmt.allowedTCPPorts = [
    config.services.prometheus.exporters.node.port
  ];

  home-ops.zrepl = {
    enable = true;
    sourceAddress = builtins.head config.site.net.mgmt.hosts4.thingstead;
    receiverAddress = builtins.head config.site.net.mgmt.hosts4.mali;
    filesystems = {
      "rpool<" = false;
      "rpool/encrypted/safe/svc<" = true;
      "rpool/encrypted/safe/persist<" = true;
      "rpool/encrypted/safe/microvms/homestead/home<" = true;
      "rpool/encrypted/safe/microvms/homestead/var_lib<" = true;
    };
  };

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
        config.systemd.services.caddy.name
        config.systemd.services.matrix-synapse.name
        config.systemd.services.postgresql.name
      ];
    };
    users = {
      enable = true;
      headless.enable = true;
      primaryUser.extraGroups = [ "wheel" ];
    };
    shell = {
      htop.enable = true;
      tmux.enable = true;
      zsh.enable = true;
    };
    editors.vim.enable = true;
    telemetry.prometheus-node-exporter = {
      enable = true;
      openFirewall = false;
    };
    impermanence.enable = true;
    boot.zfs = {
      enable = true;
      encrypted = true;
      rootPool = "rpool";
      scrubPools = [ "rpool" ];
      usePlymouth = false;
    };
    zfs.datasets.enable = true;
    nix.pruneAgedGcroots.enable = true;
    nix.buildLimits = {
      enable = true;
      idleCpu = true;
      memoryHigh = "20G";
    };
    vpn.tailscale.enable = true;
    microvm-host = {
      enable = true;
      baseZfsDataset = "rpool/encrypted/safe/microvms";
    };
  };
  home.nix-lan-cache = {
    enable = true;
    substituter = "https://${(import ../../config/moot-nix-cache.nix).host}";
  };

  security.sudo.wheelNeedsPassword = false;

  environment.persistence."/persist".directories = [
    "/var/lib/nixos"
    "/var/lib/systemd/coredump"
  ];

  environment.systemPackages = [
    pkgs.bandwhich
    pkgs.fd
    pkgs.htop
    pkgs.isd
    pkgs.lshw
    pkgs.ncdu
    pkgs.python3
    pkgs.rclone
    pkgs.ripgrep
    pkgs.smartmontools
    pkgs.tcpdump
    pkgs.tmux
    pkgs.vifm
    pkgs.yq-go
  ];

  nix.settings.narinfo-cache-positive-ttl = 3600;

  modules.zfs.datasets.properties = {
    "rpool/encrypted/safe/svc/postgresql"."mountpoint" = "/var/lib/postgresql";
  };
}

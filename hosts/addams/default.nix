{
  config,
  pkgs,
  ...
}:
let
  inherit (config.modules.users.primaryUser) username;
in
{
  imports = [
    ./hardware.nix
    ../../config
    ./networking.nix
    ./modules/firewall
    ./modules/podman.nix
    ./modules/chrony.nix
    ./modules/kea
    ./modules/powerdns.nix
    ./modules/dnsdist.nix
    ./modules/maddy.nix
    ./modules/udpbroadcastrelay.nix
    ./modules/mullvad-gateway.nix
    ./modules/ntopng.nix
    ./unifi.nix
    ./modules/crowdsec.nix
  ];
  nixcfg.deploy = {
    approval = "casey";
    sshAlias = "addams-lan";
  };
  system.stateVersion = "23.11";
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  sops.defaultSopsFile = ./secrets.sops.yaml;
  sops.secrets.gatus-heartbeat-token = { };
  sops.templates.gatus-heartbeat-env.content = ''
    GATUS_EXTERNAL_TOKEN=${config.sops.placeholder.gatus-heartbeat-token}
  '';
  site.gatus.heartbeatToken.environmentFile = config.sops.templates.gatus-heartbeat-env.path;
  time.timeZone = "Europe/Berlin";
  boot.loader.systemd-boot.enable = true;

  environment.systemPackages = with pkgs; [
    doggo
    tcpdump
    wireguard-tools
    inetutils
    iperf3
  ];

  services.tailscale.enable = true;
  # Peer relay: LAN nodes behind addams' randomized masquerade cannot
  # hole-punch to port-restricted remote NATs, so they relay through addams,
  # which holds the WAN address directly. tailscale_relay_ports in the
  # firewall must match this port.
  services.tailscale.extraSetFlags = [
    "--relay-server-port=40000"
    "--relay-server-static-endpoints=${builtins.head (builtins.split "/" config.repo.secrets.local.wan0.cidr)}:40000"
  ];

  ############################
  ## My Custom Base Modules ##
  ############################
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
        config.systemd.services.kea-dhcp4-server.name
        config.systemd.services.dnsdist.name
        config.systemd.services.unifi.name
        config.systemd.services.crowdsec.name
      ];
    };
    telemetry = {
      smartd.enable = true;
      prometheus-node-exporter.enable = true;
      prometheus-zfs-exporter.enable = true;
      prometheus-smartctl-exporter.enable = true;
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
    boot.zfs = {
      enable = true;
      encrypted = true;
      rootPool = "rpool";
      scrubPools = [ "rpool" ];
      extraPools = [ ];
      autoSnapshot.enable = false;
    };
    zfs.datasets.enable = true;
    security.default.enable = true;
    # since this is my router, we handle networking and firealling in this host config
    firewall.enable = false;
    users.enable = true;
    users.headless.enable = true;
    users.primaryUser.extraGroups = [
      "wheel"
      "kvm"
      "libvirtd"
    ];
  };

  ######################
  # Impermanence Setup #
  ######################
  environment.persistence."/persist" = {
    hideMounts = true;
    directories = [
      "/var/lib/nixos"
      "/var/lib/systemd/coredump"
      "/var/lib/tailscale"
      "/var/cache/tailscale"
    ];
    files = [ ];
  };

  systemd.tmpfiles.rules = [
    "d /persist/home/${username} 700 ${username} ${username}"
    "d /persist/home/${username}/.config 0775 ${username} ${username}  -"
    "d /persist/home/${username}/.local 755 ${username} ${username}"
    "d /persist/home/${username}/.local/state 755 ${username} ${username}"
    "d /persist/home/${username}/.local/state/zsh 755 ${username} ${username}"
  ];
}

{
  config,
  lib,
  ...
}:
let
  inherit (config.networking) hostName;
  inherit (config.modules.users.primaryUser) username;
  inherit (config.repo.secrets) home-ops;
  deweyServiceAddress = builtins.head config.site.net.svc.hosts4.${hostName};
  quineServiceAddress = builtins.head config.site.net.svc.hosts4.quine;
in
{
  imports = [
    ./hardware.nix
    ./disk-config.nix
    ./guests.nix
    (import ./household-swamp.nix (import ../../config/household-swamp.nix).host)
    ./immich-home.nix
    ./moot-home-git.nix
    ./opencloud-home.nix
    ./opencloud-work.nix
    ../../config
    ../../config/home-ops.nix
    ../../modules/site-net
  ];
  system.stateVersion = "23.11";
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  repo.secretFiles.home-ops = ../../secrets/home-ops.nix;
  sops.defaultSopsFile = ./secrets.sops.yaml;
  modules.motd = {
    enable = true;
    disks = [
      "/"
      "/nix"
      "/persist"
      "/boot"
      "/mnt/downloads"
    ];
  };
  modules.boot.zfs.scrubPools = lib.mkForce [
    "rpool"
    "tank"
  ];
  modules.boot.zfs.trimPools = [
    "rpool"
    "tank"
  ];
  users.users.${username}.linger = true;

  modules.vpn.tailscale.enable = true;
  modules.networking.systemd-netns-private.namespaces.home-dl.egress = {
    source = home-ops.subnets.home-dl.hostAddr;
    interface = "prim";
    onLinkSubnet = config.site.net.prim.subnet4;
    gateway = lib.head config.site.net.prim.hosts4.${config.site.net.prim.dhcp.router};
    routingTable = 100;
  };
  modules.microvm-host = {
    enable = true;
    baseZfsDataset = "rpool/encrypted/safe/microvms";
  };

  networking.firewall.interfaces.mgmt.allowedTCPPorts = [
    config.modules.services.caddy.edge.directWan.listenPort
  ];
  networking.firewall.interfaces.prim.allowedTCPPorts = [ 8096 ];
  modules.services.caddy.edge.directWan = {
    enable = true;
    listenAddress = builtins.head config.site.net.mgmt.hosts4.${hostName};
  };
  modules.services.caddy.edge = {
    certificateDomains = [
      home-ops.homeDomain
      home-ops.workDomain
    ];
    acmeEmail = config.repo.secrets.global.email.acme;
  };
  home-ops = {
    enable = true;
    postgresql.enable = true;
    mariadb.enable = true;
    containers.enable = true;
    apps = {
      audiobookshelf.enable = true;
      filebrowser-quantum.enable = true;
      roon-server.enable = true;
      davis.enable = true;
      paperless.enable = true;
      jellyfin.enable = true;
      home-dl.enable = true;
      calibre.enable = false;
      calibre-web.enable = false;
      bookorbit.enable = true;
      koreader-sync.enable = false;
      #archivebox.enable = true;
      matrix-synapse.enable = true;
      influxdb.enable = true;
      git-archive.enable = true;
      forgejo.enable = true;
      #actual-server.enable = true;
      atuin-sync.enable = true;
      snowflake-proxy.enable = true;
      #my-y2r.enable = true;
      #tubearchivist.enable = true;
      invoiceninja.enable = true;
      stirling-pdf.enable = true;
      navidrome.enable = true;
      subwave.enable = true;
      kagi-search.enable = true;
      fdroid-repo.enable = true;
    };
    dns.resolveTailnet = true;
  };
  modules.services.navidrome = {
    listenAddress = deweyServiceAddress;
    listenInterface = "svc";
    allowedClientIPv4Ranges = [ "${quineServiceAddress}/32" ];
  };
  modules.services.subwave = {
    cacheNfsShare = "fast/services/subwave-cache";
    navidromeUrl = "http://${deweyServiceAddress}:${toString home-ops.ports.navidrome}";
    analyzer.url = "http://${quineServiceAddress}:4084";
    extraSecrets.ANTHROPIC_API_KEY = "op://home-ops-prod/subwave/anthropic-api-key";
  };
  modules.services.kagi-search.exemptAddresses = [
    (builtins.head config.site.net.prim.hosts4.${hostName})
  ];
  modules.services.paperless.oidc = {
    enable = true;
    mode = "enforced";
  };
  modules.services.paperless-gpt = {
    enable = true;
    domain = "paperless-gpt.${config.repo.secrets.home-ops.homeDomain}";
  };

  modules.services.ingress-home-assistant.enable = true;
  modules.services.ingress-octoprint.enable = true;
  modules.services.ingress-nixbot.enable = true;
  modules.services.ingress-phoniebox.enable = true;

  inherit (config.repo.secrets.site) site;
  systemd.network = {
    links = {
      "10-lan0" = {
        matchConfig.PermanentMACAddress = config.repo.secrets.site.site.hosts.dewey.interfaces.lan0.hwaddr;
        linkConfig.Name = "lan0";
      };
      "10-lan1" = {
        matchConfig.PermanentMACAddress = config.repo.secrets.local.lan1.hwaddr;
        linkConfig.Name = "lan1";
      };
    };
    networks = {
      "10-lan1" =
        let

          hostConfig = config.site.hosts.${hostName};
          hostBridges = lib.naturalSort (
            lib.mori.keys (lib.mori.filter (_: iface: iface.type == "bridge") hostConfig.interfaces)
          );
          vlansForThisIface = lib.mori.filter (
            bridgeName:
            (hostConfig.interfaces.${bridgeName}.parent != null)
            && (hostConfig.interfaces.${bridgeName}.parent == "lan1")
          ) hostBridges;
        in
        {
          matchConfig.Name = "lan1";
          networkConfig = {
            DHCPServer = false;
            VLAN = map (net: "vlan-${net}") vlansForThisIface;
            LinkLocalAddressing = false;
            LLDP = true;
            EmitLLDP = true;
            Description = "I am the 10gbe sfp+ link";
          };
          linkConfig = {
            MTUBytes = 9000;
            RequiredForOnline = "carrier";
          };
        };
    };
  };
}

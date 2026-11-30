{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  hostPkgs = import inputs.nixpkgs {
    system = pkgs.stdenv.hostPlatform.system;
    config.allowUnfree = true;
    overlays = [
      (import ../lib inputs)
      (import ../overlays/nixpkgs-mine-packages.nix inputs)
    ];
  };
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    specialArgs.lib = hostPkgs.lib;
    modules = [
      ../modules/zfs-attrs.nix
      ../modules/motd.nix
      ../modules/services/home-dl.nix
      {
        disabledModules = [
          ../modules/services/home-dl/qbittorrent.nix
          ../modules/services/home-dl/slskd.nix
        ];
        options = {
          modules.networking.systemd-netns-private = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
          modules.services.caddy.routes = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
          modules.services.caddy.protectedRoutes = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
          repo.secrets = lib.mkOption { type = lib.types.attrs; };
          site.gatus = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
        };
      }
      {
        nixpkgs.pkgs = hostPkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        repo.secrets = {
          global.nodes.mali.dataCIDR = "192.0.2.1/24";
          home-ops = {
            users.media.name = "media";
            groups.media.name = "media";
          };
        };
        site.gatus.groups.media = "Media";
        modules.zfs.datasets.enable = true;
        modules.services.home-dl = {
          enable = true;
          baseDomain = "example.test";
          mediaNfsShare = "tank2/media";
          subnet = {
            hostAddr = "192.0.2.1/30";
            nsAddr = "192.0.2.2/30";
          };
        };
      }
    ];
  };
  services = evaluated.config.systemd.services;
  downloadServiceUnits = map (name: services.${name}) [
    "prowlarr"
    "qbittorrent"
    "radarr"
    "sabnzbd"
    "slskd"
    "sonarr"
  ];
  quiUnit = services.qui;
  recyclarrUnit = services.recyclarr;
  zfsServiceUnits = downloadServiceUnits ++ [
    quiUnit
    recyclarrUnit
    services.seerr
  ];
  nfsServiceUnits = map (name: services.${name}) [
    "prowlarr"
    "radarr"
    "sabnzbd"
    "sonarr"
  ];
  dependencyNames = service: service.requires ++ service.wants ++ service.after ++ service.bindsTo;
  nfsMount = "mnt-mali-tank2-media.mount";
  nativeZfsMounts = [
    "mnt-downloads.mount"
    "var-lib-private-home\\x2ddl.mount"
  ];
  hasReadiness =
    service:
    builtins.elem "zfs-datasets.service" service.requires
    && builtins.elem "zfs-datasets.service" service.after
    && builtins.elem "zfs-mount.service" service.bindsTo;
in
assert lib.all hasReadiness zfsServiceUnits;
assert lib.all (
  service: lib.all (mount: !(builtins.elem mount (dependencyNames service))) nativeZfsMounts
) zfsServiceUnits;
assert lib.all (
  service: builtins.elem nfsMount service.after && builtins.elem nfsMount service.bindsTo
) nfsServiceUnits;
assert lib.all (
  service:
  service.unitConfig.AssertPathIsMountPoint == [
    "/var/lib/private/home-dl"
    "/mnt/downloads"
  ]
) downloadServiceUnits;
assert quiUnit.unitConfig.AssertPathIsMountPoint == [ "/var/lib/private/home-dl" ];
assert recyclarrUnit.unitConfig.AssertPathIsMountPoint == [ "/var/lib/private/home-dl" ];
assert lib.all (
  service:
  lib.all (path: builtins.elem path service.unitConfig.RequiresMountsFor) [
    "/var/lib/private/home-dl"
    "/mnt/downloads"
  ]
) downloadServiceUnits;
assert quiUnit.unitConfig.RequiresMountsFor == [ "/var/lib/private/home-dl" ];
assert recyclarrUnit.unitConfig.RequiresMountsFor == [ "/var/lib/private/home-dl" ];
assert services.seerr.unitConfig.AssertPathIsMountPoint == [ "/var/lib/private/home-dl" ];
assert services.seerr.serviceConfig.StateDirectory == "home-dl/seerr";
assert evaluated.config.services.seerr.configDir == "/var/lib/home-dl/seerr";
assert evaluated.config.services.seerr.enable && !evaluated.config.services.seerr.openFirewall;
assert !(builtins.elem nfsMount (dependencyNames services.seerr));
assert
  evaluated.config.modules.services.caddy.protectedRoutes.seerr == {
    publicHost = "requests.example.test";
    upstream = "http://127.0.0.1:5055";
    healthCheckPath = "/api/v1/status";
    requiredGroups = [
      "admins"
      "media_watch"
    ];
  };
assert !(evaluated.config.modules.services.caddy.routes ? seerr);
assert builtins.any (
  endpoint: endpoint.name == "Seerr" && endpoint.url == "https://requests.example.test/_health/gatus"
) evaluated.config.site.gatus.endpoints;
# External UI authentication must be paired with backend isolation and SSO routes.
assert lib.all
  (
    name:
    let
      service = services.${name};
      prefix = lib.toUpper name;
      route = evaluated.config.modules.services.caddy.protectedRoutes.${name};
    in
    service.environment."${prefix}__AUTH__ENABLED" == "false"
    && service.environment."${prefix}__AUTH__METHOD" == "External"
    && service.environment."${prefix}__AUTH__REQUIRED" == "Enabled"
    && builtins.elem "nftables.service" service.requires
    && builtins.elem "nftables.service" service.after
    && route.publicHost == "${name}.example.test"
    && !(evaluated.config.modules.services.caddy.routes ? ${name})
    && (route.bypassPathPrefixes or [ ]) == [ ]
  )
  [
    "sonarr"
    "radarr"
  ];
assert evaluated.config.networking.nftables.enable;
assert evaluated.config.networking.nftables.tables.home-dl-auth.family == "inet";
assert lib.hasInfix ''oifname "home-dl-host" tcp dport { 7878, 8989 } counter drop''
  evaluated.config.networking.nftables.tables.home-dl-auth.content;
pkgs.runCommand "home-dl-zfs-readiness-evaluation" { } "touch $out"

{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  extendedPkgs = import inputs.nixpkgs {
    system = pkgs.stdenv.hostPlatform.system;
    overlays = [ (import ../lib inputs) ] ++ import ../pkgs/default.nix inputs;
  };
  secretFile = pkgs.writeText "navidrome-caddy-secrets.yaml" "{}\n";
  musicFolder = "/mnt/mali/tank2/media/music";
  dataset = "rpool/encrypted/safe/svc/navidrome";

  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    specialArgs.lib = extendedPkgs.lib;
    modules = [
      inputs.sops-nix.nixosModules.sops
      inputs.impermanence.nixosModules.impermanence
      ../modules/zfs-attrs.nix
      ../modules/motd.nix
      ../modules/services/caddy.nix
      ../modules/services/onepassword-systemd-credentials.nix
      ../modules/site/gatus.nix
      ../modules/services/navidrome.nix
      {
        options.repo.secrets.global.nodes.mali.dataCIDR = lib.mkOption { type = lib.types.str; };
      }
      {
        nixpkgs.pkgs = extendedPkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        modules.services.caddy.edge = {
          certificateDomains = [ "example.test" ];
          acmeEmail = "admin@example.test";
        };
        repo.secrets.global.nodes.mali.dataCIDR = "192.0.2.1/24";
        users.groups.media.gid = 2000;
        modules.zfs.datasets.enable = true;
        modules.services.navidrome = {
          enable = true;
          domain = "navidrome.example.test";
          allowedRemoteIPs = [
            "192.0.2.0/24"
            "100.64.0.0/10"
          ];
          nfsShare = "tank2/media";
          user = {
            name = "navidrome";
            uid = 3100;
          };
          group = {
            name = "navidrome";
            gid = 3100;
          };
        };
      }
    ];
  };
  cfg = evaluated.config;
  settings = cfg.services.navidrome.settings;
  unit = cfg.systemd.services.navidrome;
  route = cfg.modules.services.caddy.routes.navidrome;
  failedAssertions = config: builtins.filter (a: !a.assertion) config.assertions;

  openFirewall =
    (evaluated.extendModules {
      modules = [ { networking.firewall.allowedTCPPorts = [ 4533 ]; } ];
    }).config;
in
assert failedAssertions cfg == [ ];
assert lib.any (a: lib.hasInfix "Navidrome port 4533" a.message) (failedAssertions openFirewall);

assert cfg.services.navidrome.enable;
assert !cfg.services.navidrome.openFirewall;
assert !(builtins.elem 4533 cfg.networking.firewall.allowedTCPPorts);
assert settings.Address == "0.0.0.0";
assert settings.Port == 4533;
assert settings.MusicFolder == musicFolder;
assert settings.DataFolder == "/var/lib/navidrome";
assert !settings.EnableInsightsCollector;
assert settings.Subsonic.DefaultReportRealPath;

assert cfg.users.users.navidrome.uid == 3100;
assert cfg.users.users.navidrome.isSystemUser;
assert cfg.users.users.navidrome.group == "navidrome";
assert builtins.elem "media" cfg.users.users.navidrome.extraGroups;
assert cfg.users.groups.navidrome.gid == 3100;
assert unit.serviceConfig.User == "navidrome";

assert cfg.fileSystems."/mnt/mali/tank2/media".fsType == "nfs";
assert cfg.fileSystems."/mnt/mali/tank2/media".device == "192.0.2.1:/mnt/tank2/media";
assert cfg.modules.zfs.datasets.properties.${dataset}.mountpoint == "/var/lib/navidrome";
assert cfg.modules.zfs.datasets.properties.${dataset}."com.sun:auto-snapshot" == "false";
assert cfg.modules.zfs.datasets.services.${dataset} == [ "navidrome" ];
assert builtins.elem "zfs-datasets.service" unit.requires;

assert builtins.elem "mnt-mali-tank2-media.mount" unit.after;
assert builtins.elem "mnt-mali-tank2-media.mount" unit.bindsTo;
assert builtins.elem "/mnt/mali/tank2/media" unit.unitConfig.RequiresMountsFor;
assert builtins.elem "/var/lib/navidrome" unit.unitConfig.RequiresMountsFor;
assert builtins.elem "media" unit.serviceConfig.SupplementaryGroups;
assert !unit.serviceConfig.PrivateUsers;
assert builtins.elem musicFolder unit.serviceConfig.BindReadOnlyPaths;
assert builtins.elem "/var/lib/navidrome" unit.serviceConfig.BindPaths;

assert route.publicHost == "navidrome.example.test";
assert route.upstream == "http://127.0.0.1:4533";
assert
  route.allowedRemoteIPs == [
    "192.0.2.0/24"
    "100.64.0.0/10"
  ];
assert builtins.any (
  endpoint:
  endpoint.name == "Navidrome"
  && endpoint.group == cfg.site.gatus.groups.media
  && endpoint.url == "https://navidrome.example.test/ping"
) cfg.site.gatus.endpoints;
assert builtins.elem "navidrome.service" cfg.modules.motd.units;
pkgs.runCommand "navidrome-evaluation" { } "touch $out"

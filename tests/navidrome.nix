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

  extend =
    module:
    (evaluated.extendModules {
      modules = [ module ];
    }).config;
  failsWith = message: module: lib.any (a: a.message == message) (failedAssertions (extend module));
  wildcardMessage = "modules.services.navidrome.listenAddress must not be a wildcard";
  pairMessage = "modules.services.navidrome.listenInterface and allowedClientIPv4Ranges must be set together";
  directCfg = extend {
    modules.services.navidrome = {
      listenAddress = "192.0.2.14";
      listenInterface = "svc";
      allowedClientIPv4Ranges = [
        "192.0.2.5/32"
        "198.51.100.0/24"
      ];
    };
  };
in
assert failedAssertions cfg == [ ];
assert failedAssertions directCfg == [ ];
assert failsWith
  "Navidrome port 4533 must not be in networking.firewall.allowedTCPPorts; use listenInterface and allowedClientIPv4Ranges"
  {
    networking.firewall.allowedTCPPorts = [ 4533 ];
  };
assert failsWith wildcardMessage { modules.services.navidrome.listenAddress = "0.0.0.0"; };
assert failsWith wildcardMessage { modules.services.navidrome.listenAddress = "::"; };
assert failsWith pairMessage { modules.services.navidrome.listenInterface = "svc"; };
assert failsWith pairMessage {
  modules.services.navidrome.allowedClientIPv4Ranges = [ "192.0.2.5/32" ];
};

assert cfg.services.navidrome.enable;
assert !cfg.services.navidrome.openFirewall;
assert !(builtins.elem 4533 cfg.networking.firewall.allowedTCPPorts);
assert settings.Address == "127.0.0.1";
assert !(lib.hasInfix "Navidrome" cfg.networking.firewall.extraInputRules);
assert directCfg.services.navidrome.settings.Address == "192.0.2.14";
assert lib.hasInfix
  ''iifname "svc" ip saddr { 192.0.2.5/32, 198.51.100.0/24 } tcp dport 4533 accept comment "Navidrome"''
  directCfg.networking.firewall.extraInputRules;
assert !(cfg.networking.nftables.tables ? navidrome-guard);
assert directCfg.networking.nftables.tables.navidrome-guard.family == "inet";
assert lib.hasInfix "priority filter - 1; policy accept;"
  directCfg.networking.nftables.tables.navidrome-guard.content;
assert lib.hasInfix ''iifname "lo" accept''
  directCfg.networking.nftables.tables.navidrome-guard.content;
assert lib.hasInfix
  ''iifname "svc" ip saddr { 192.0.2.5/32, 198.51.100.0/24 } ip daddr 192.0.2.14 tcp dport 4533 accept''
  directCfg.networking.nftables.tables.navidrome-guard.content;
assert lib.hasInfix "ip daddr 192.0.2.14 tcp dport 4533 drop"
  directCfg.networking.nftables.tables.navidrome-guard.content;
assert !(builtins.elem 4533 directCfg.networking.firewall.allowedTCPPorts);
assert directCfg.modules.services.caddy.routes.navidrome.upstream == "http://192.0.2.14:4533";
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
assert
  !(builtins.tryEval (extend { users.users.navidrome.uid = 9999; }).users.users.navidrome.uid)
  .success;
assert
  !(builtins.tryEval (extend { users.users.navidrome.group = "other"; }).users.users.navidrome.group)
  .success;
assert
  !(builtins.tryEval (extend { users.groups.navidrome.gid = 9999; }).users.groups.navidrome.gid)
  .success;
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

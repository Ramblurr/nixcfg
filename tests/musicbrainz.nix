{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  extendedPkgs = import inputs.nixpkgs {
    system = pkgs.stdenv.hostPlatform.system;
    overlays = [ (import ../lib inputs) ];
  };
  secretFile = pkgs.writeText "musicbrainz-test-secrets.yaml" "{}\n";
  evaluate =
    {
      musicbrainz ? { },
      onepasswordEnable ? true,
    }:
    inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      specialArgs.lib = extendedPkgs.lib;
      modules = [
        (import ../modules/quadlet-nix.nix inputs)
        inputs.impermanence.nixosModules.impermanence
        inputs.sops-nix.nixosModules.sops
        ../modules/zfs-attrs.nix
        ../modules/motd.nix
        ../modules/site/gatus.nix
        ../modules/site/gatus-heartbeats.nix
        ../modules/site/gatus-heartbeats-onepassword.nix
        ../modules/services/caddy.nix
        ../modules/services/podman.nix
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/musicbrainz.nix
        {
          options.repo.secrets = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
          options.site.net = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
        }
        {
          nixpkgs.pkgs = pkgs;
          networking.hostName = "debord";
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          sops.defaultSopsFile = secretFile;
          sops.age.keyFile = "/tmp/age-key.txt";
          site.net.mgmt.hosts4.onepassword-connect = [ "192.0.2.22" ];
          repo.secrets.global.domain.home = "example.test";
          modules.zfs.datasets.enable = true;
          modules.services.onepassword-systemd-credentials = {
            enable = onepasswordEnable;
            connectHosts = [ "https://127.0.0.1:9443" ];
            bootstrapTokenFile = "/run/test-connect-token";
          };
          modules.services.caddy.edge = {
            certificateDomains = [ "example.test" ];
            acmeEmail = "admin@example.test";
          };
          modules.services.musicbrainz = {
            enable = true;
            domain = "musicbrainz.example.test";
            zfsDataset = "tank/encrypted/musicbrainz";
            replicationToken = "op://home-ops-prod/musicbrainz/credential";
            allowedRemoteIPs = [
              "10.9.4.0/23"
              "100.64.0.0/10"
            ];
          }
          // musicbrainz;
        }
      ];
    };
  failedAssertions =
    config: map (entry: entry.message) (lib.filter (entry: !entry.assertion) config.assertions);
  failuresFor = args: failedAssertions (evaluate args).config;

  cfg = (evaluate { }).config;
  mb = cfg.modules.services.musicbrainz;
  containers = cfg.virtualisation.quadlet.containers;
  search = containers.musicbrainz-search;
  web = containers.musicbrainz;
  bootstrap = cfg.systemd.services.musicbrainz-bootstrap;
  refresh = cfg.systemd.services.musicbrainz-search-refresh;
  replication = cfg.systemd.services.musicbrainz-replication;
  gatusSearch = lib.findFirst (
    check: check.name == "MusicBrainz Search"
  ) null cfg.site.gatus.endpoints;
  hasLine = text: line: builtins.elem line (lib.splitString "\n" text);
  execStartOf = unit: builtins.head (lib.toList unit.serviceConfig.ExecStart);
  reconcile = lib.findFirst (lib.hasSuffix "-musicbrainz-reconcile") null (
    lib.splitString " " (execStartOf refresh)
  );
  pgdataMarker = "/var/lib/musicbrainz/pgdata/.musicbrainz-imported";
  solrMarker = "/var/lib/musicbrainz/solr/musicbrainz-loaded-backup";
in
assert
  failedAssertions cfg == [ ]
  || throw "failed MusicBrainz assertions: ${lib.concatStringsSep "; " (failedAssertions cfg)}";
assert builtins.elem "MusicBrainz images must be pinned by digest." (failuresFor {
  musicbrainz.images.search = "docker.io/metabrainz/mb-solr:4.1.0";
});
assert builtins.elem "MusicBrainz replication requires the 1Password systemd credential provider."
  (failuresFor {
    onepasswordEnable = false;
  });

assert lib.all (unit: unit.uid == 3027) (builtins.attrValues containers);
assert lib.all ({ name, image }: hasLine containers.${name}.text "Image=${mb.images.${image}}") [
  {
    name = "musicbrainz";
    image = "musicbrainz";
  }
  {
    name = "musicbrainz-db";
    image = "db";
  }
  {
    name = "musicbrainz-search";
    image = "search";
  }
  {
    name = "musicbrainz-valkey";
    image = "valkey";
  }
];
assert hasLine search.text "Exec=start-musicbrainz-solrcloud";
assert hasLine search.text "Environment=SOLR_HOST=search";
assert hasLine search.text "StopTimeout=120";
assert hasLine web.text "RunInit=true";
assert hasLine web.text "PublishPort=127.0.0.1:10027:5000";
assert lib.all (dependency: hasLine web.text "Requires=${dependency}.service") [
  "musicbrainz-db"
  "musicbrainz-search"
  "musicbrainz-valkey"
];

assert builtins.elem "multi-user.target" bootstrap.wantedBy;
assert
  bootstrap.unitConfig.ConditionPathExists == [
    "|!${pgdataMarker}"
    "|!${solrMarker}"
  ];
assert bootstrap.serviceConfig.Restart == "on-failure";
assert execStartOf bootstrap == execStartOf refresh;
assert lib.hasInfix "flock --close /run/user/3027/musicbrainz-reconcile.lock" (execStartOf refresh);
assert cfg.systemd.timers.musicbrainz-search-refresh.timerConfig.OnCalendar == "weekly";

assert replication.unitConfig.ConditionPathExists == pgdataMarker;
assert cfg.systemd.timers.musicbrainz-replication.timerConfig.OnCalendar == "hourly";
assert
  cfg.modules.services.onepassword-systemd-credentials.consumers.musicbrainz-replication.metabrainz-access-token
  == "op://home-ops-prod/musicbrainz/credential";
assert builtins.elem "onepassword-credential-provider.socket" replication.requires;
assert builtins.elem
  "metabrainz-access-token:${cfg.modules.services.onepassword-systemd-credentials.socketPath}"
  replication.serviceConfig.LoadCredential;
assert lib.any (lib.hasInfix "gatus-heartbeat") (
  lib.toList replication.serviceConfig.ExecStartPost
);
assert lib.any (lib.hasInfix "gatus-heartbeat") (lib.toList refresh.serviceConfig.ExecStartPost);

assert
  gatusSearch.url
  == "https://musicbrainz.example.test/ws/2/artist?query=arid:b10bbbfc-cf9e-42e0-be17-e2c3e1d2600d&fmt=json";
assert builtins.elem "[BODY].count == 1" gatusSearch.conditions;
assert lib.hasInfix "@plain_musicbrainz_allowed remote_ip 10.9.4.0/23 100.64.0.0/10"
  cfg.services.caddy.extraConfig;
assert cfg.modules.services.podman.enable;
assert lib.all (timer: builtins.elem timer cfg.modules.motd.units) [
  "musicbrainz-replication.timer"
  "musicbrainz-search-refresh.timer"
];
assert
  cfg.modules.zfs.datasets.properties."tank/encrypted/musicbrainz" == {
    mountpoint = "/var/lib/musicbrainz";
    "com.sun:auto-snapshot" = "false";
  };
pkgs.runCommand "musicbrainz-test" { nativeBuildInputs = [ pkgs.shellcheck ]; } ''
  loader=$(grep -o '/nix/store/[^)]*-musicbrainz-load-search-indexes.sh' ${reconcile})
  shellcheck -s bash ${reconcile} "$loader"
  touch "$out"
''

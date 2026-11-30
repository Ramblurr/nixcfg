{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.musicbrainz;
  uid = toString cfg.user.uid;
  userUnit = "user@${uid}";

  pgdataDir = "${cfg.dataDir}/pgdata";
  solrDir = "${cfg.dataDir}/solr";
  dumpsDir = "${cfg.dataDir}/dumps";
  dbDumpDir = "${dumpsDir}/db";
  solrDumpDir = "${dumpsDir}/solr";
  secretsDir = "/run/musicbrainz";
  convergedMarker = "${cfg.dataDir}/bootstrap-converged";
  datasets = {
    ${cfg.zfsDataset} = {
      mountpoint = cfg.dataDir;
      "com.sun:auto-snapshot" = "false";
    };
    "${cfg.zfsDataset}/pgdata" = {
      mountpoint = pgdataDir;
      recordsize = "16K";
    };
    "${cfg.zfsDataset}/solr".mountpoint = solrDir;
    "${cfg.zfsDataset}/dumps" = {
      mountpoint = dumpsDir;
      recordsize = "1M";
    };
  };

  postgresCredentials = [
    "POSTGRES_USER=musicbrainz"
    "POSTGRES_PASSWORD=musicbrainz"
  ];

  containers = {
    musicbrainz-db.containerConfig = {
      Image = cfg.images.db;
      NetworkAlias = [ "db" ];
      UserNS = "keep-id:uid=999,gid=999";
      Exec = "postgres -c shared_buffers=${cfg.memory.postgresSharedBuffers}";
      ShmSize = "2g";
      StopTimeout = 120;
      Environment = postgresCredentials;
      Volume = [ "${pgdataDir}:/var/lib/postgresql" ];
      HealthCmd = "pg_isready -U musicbrainz";
      HealthInterval = "10s";
      HealthStartPeriod = "60s";
      Notify = "healthy";
    };

    musicbrainz-search.containerConfig = {
      Image = cfg.images.search;
      NetworkAlias = [ "search" ];
      UserNS = "keep-id:uid=8983,gid=8983";
      Environment = [
        "SOLR_HEAP=${cfg.memory.solrHeap}"
        "LOG4J_FORMAT_MSG_NO_LOOKUPS=true"
      ];
      Volume = [
        "${dbDumpDir}:/media/dbdump:ro"
        "${solrDir}:/var/solr"
        "${solrDumpDir}:/var/cache/musicbrainz/solr-backups"
      ];
      HealthCmd = "curl -fsS -o /dev/null http://localhost:8983/solr/admin/info/system";
      HealthInterval = "30s";
      HealthStartPeriod = "120s";
      Notify = "healthy";
    };

    musicbrainz-valkey.containerConfig = {
      Image = cfg.images.valkey;
      NetworkAlias = [ "valkey" ];
    };

    musicbrainz = {
      dependsOn = [
        "musicbrainz-db"
        "musicbrainz-search"
        "musicbrainz-valkey"
      ];
      containerConfig = {
        Image = cfg.images.musicbrainz;
        PublishPort = [ "127.0.0.1:${toString cfg.ports.http}:5000" ];
        Environment = postgresCredentials ++ [
          "MUSICBRAINZ_USE_PROXY=1"
          "MUSICBRAINZ_WEB_SERVER_HOST=${cfg.domain}"
          "MUSICBRAINZ_WEB_SERVER_PORT=443"
        ];
        Volume = [
          "${dbDumpDir}:/media/dbdump"
          "${solrDumpDir}:/var/cache/musicbrainz/solr-backups:ro"
          "${secretsDir}:/run/secrets:ro"
        ];
      };
    };
  };

  importedComment = "musicbrainz-bootstrap: import complete";

  importDatabase = ''
    set -euo pipefail
    export PGPASSWORD="$POSTGRES_PASSWORD"
    admin() {
      psql -h "$MUSICBRAINZ_POSTGRES_SERVER" -U "$POSTGRES_USER" -d postgres \
        -v ON_ERROR_STOP=1 -tAc "$1"
    }
    state=$(admin "SELECT coalesce(shobj_description(oid, 'pg_database'), 'partial')
      FROM pg_database WHERE datname = 'musicbrainz_db'")
    case "$state" in
      ${lib.escapeShellArg importedComment}) exit 0 ;;
      partial) admin "DROP DATABASE musicbrainz_db WITH (FORCE)" ;;
    esac
    createdb.sh -fetch
    admin "COMMENT ON DATABASE musicbrainz_db IS '${importedComment}'"
  '';

  loadSearchIndexes = ''
    set -euo pipefail
    base=''${MUSICBRAINZ_BASE_DOWNLOAD_URL:-https://data.metabrainz.org/pub/musicbrainz}
    loaded=/var/solr/musicbrainz-loaded-backup
    latest=$(wget -qO- "$base/data/solr-backups/LATEST")
    if [ "$(cat "$loaded" 2>/dev/null)" != "$latest" ]; then
      fetch-backup-archives
      load-backup-archives
      cp /var/cache/musicbrainz/solr-backups/LATEST "$loaded"
    fi
    remove-backup-archives
  '';

  reconcile = pkgs.writeShellScript "musicbrainz-reconcile" ''
    set -euo pipefail
    podman wait --condition=healthy musicbrainz-db
    podman wait --condition=running musicbrainz
    podman exec musicbrainz flock /tmp/musicbrainz-db.lock \
      bash -c ${lib.escapeShellArg importDatabase}
    podman wait --condition=healthy musicbrainz-search
    podman exec musicbrainz-search flock /tmp/musicbrainz-search.lock \
      bash -c ${lib.escapeShellArg loadSearchIndexes}
    touch ${convergedMarker}
  '';

  replicate = pkgs.writeShellScript "musicbrainz-replicate" ''
    set -euo pipefail
    install -m 0400 "$CREDENTIALS_DIRECTORY/metabrainz-access-token" \
      ${secretsDir}/metabrainz_access_token.new
    mv -f ${secretsDir}/metabrainz_access_token.new ${secretsDir}/metabrainz_access_token
    podman exec musicbrainz flock /tmp/musicbrainz-db.lock \
      bash -c 'cd /musicbrainz-server && exec carton exec -- ./admin/replication/LoadReplicationChanges'
  '';

  jobService = {
    wants = [ "${userUnit}.service" ];
    after = [ "${userUnit}.service" ];
    path = [
      config.virtualisation.podman.package
      "/run/wrappers"
    ];
    environment.XDG_RUNTIME_DIR = "/run/user/${uid}";
    restartIfChanged = false;
    serviceConfig = {
      User = cfg.user.name;
      Group = cfg.group.name;
    };
  };
in
{
  options.modules.services.musicbrainz = {
    enable = lib.mkEnableOption "a MusicBrainz mirror with search and hourly replication";

    domain = lib.mkOption {
      type = lib.types.nonEmptyStr;
      example = "musicbrainz.example.com";
      description = "Hostname of the Caddy route; MusicBrainz builds its URLs from it.";
    };

    allowedRemoteIPs = lib.mkOption {
      type = lib.types.nonEmptyListOf lib.types.nonEmptyStr;
      description = "Peer IP addresses or CIDRs admitted by the Caddy route.";
    };

    dataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/musicbrainz";
      description = "Home of the rootless service user, holding Podman storage and all mirror data.";
    };

    zfsDataset = lib.mkOption {
      type = lib.types.nonEmptyStr;
      example = "tank/encrypted/musicbrainz";
      description = ''
        ZFS dataset mounted at dataDir, with pgdata, solr and dumps children.
        The data is a rebuildable cache: keep it out of replication and backups.
      '';
    };

    user = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "musicbrainz";
        description = "User that owns and runs the rootless MusicBrainz Quadlets.";
      };

      uid = lib.mkOption {
        type = lib.types.int;
        default = 3027;
        description = "UID of the rootless MusicBrainz service user.";
      };
    };

    group = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "musicbrainz";
        description = "Primary group of the MusicBrainz service user.";
      };

      gid = lib.mkOption {
        type = lib.types.int;
        default = 3027;
        description = "GID of the MusicBrainz service group.";
      };
    };

    ports.http = lib.mkOption {
      type = lib.types.port;
      default = 10027;
      description = "Loopback port of the MusicBrainz web server.";
    };

    replicationToken = lib.mkOption {
      type = lib.types.strMatching "^op://.+";
      description = "1Password reference of the MetaBrainz access token used for replication.";
    };

    memory = {
      postgresSharedBuffers = lib.mkOption {
        type = lib.types.strMatching "^[0-9]+[kMG]B$";
        default = "4GB";
        description = "PostgreSQL shared_buffers; upstream defaults to 2048MB.";
      };

      solrHeap = lib.mkOption {
        type = lib.types.strMatching "^[0-9]+[mg]$";
        default = "4g";
        description = "Solr JVM heap (SOLR_HEAP); upstream defaults to 2g.";
      };
    };

    images = {
      musicbrainz = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "docker.io/metabrainz/musicbrainz-docker-musicbrainz:v-2026-09-21.0-build0@sha256:791a31e4a7933aa6c55ae5f59054daf2ecc870dd329eb85fbb87f87a8b60e716";
        description = ''
          MusicBrainz Server image. A release that raises the schema sequence
          needs upstream's upgrade-db-schema.sh before replication resumes.
        '';
      };

      db = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "docker.io/metabrainz/musicbrainz-docker-db:18-build0@sha256:15809586e1a1ebd89c328bb680ea164b0e6a1d0a2c3ef6db7934d88062e34fc8";
        description = "PostgreSQL image prepared for MusicBrainz.";
      };

      search = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "docker.io/metabrainz/mb-solr:4.1.0@sha256:d1ddb06f3b3b5e113a8aa8780c4f899b7e1233d1c3c475643b4fbeb907fbd381";
        description = "MusicBrainz Solr image.";
      };

      valkey = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "docker.io/valkey/valkey:9.2.1-alpine@sha256:3ad5a213cb1bc2fd4a113c89b6248a88655a6bf1dda69519d04e03cd3e3d2742";
        description = "Valkey image for the MusicBrainz cache and sessions.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = config.modules.services.onepassword-systemd-credentials.enable;
        message = "MusicBrainz replication requires the 1Password systemd credential provider.";
      }
      {
        assertion = config.modules.zfs.datasets.enable;
        message = "MusicBrainz requires declarative ZFS datasets.";
      }
      {
        assertion = lib.all (image: lib.hasInfix "@sha256:" image) (builtins.attrValues cfg.images);
        message = "MusicBrainz images must be pinned by digest.";
      }
    ];

    users.users.${cfg.user.name} = {
      inherit (cfg.user) name uid;
      isNormalUser = true;
      group = cfg.group.name;
      home = cfg.dataDir;
      createHome = false;
      shell = pkgs.shadow;
      linger = true;
      autoSubUidGidRange = true;
    };

    users.groups.${cfg.group.name} = {
      inherit (cfg.group) name gid;
    };

    modules.zfs.datasets = {
      properties = datasets;
      services = lib.mapAttrs (_: _: [ userUnit ]) datasets;
    };

    systemd.tmpfiles.rules = [
      "d '${cfg.dataDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${pgdataDir}' 0700 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${solrDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${dumpsDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${dbDumpDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${solrDumpDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "f '${dbDumpDir}/.for-non-commercial-use' 0640 ${cfg.user.name} ${cfg.group.name} - -"
      "f '${solrDumpDir}/.for-non-commercial-use' 0640 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${secretsDir}' 0700 ${cfg.user.name} ${cfg.group.name} - -"
    ];

    systemd.services.${userUnit} = {
      overrideStrategy = "asDropin";
      restartIfChanged = false;
    };

    systemd.slices."user-${uid}" = {
      overrideStrategy = "asDropin";
      sliceConfig = {
        CPUWeight = 20;
        IOWeight = 20;
      };
    };

    virtualisation.quadlet = {
      enable = true;

      networks.musicbrainz = {
        uid = cfg.user.uid;
        autoStart = true;
        networkConfig.NetworkName = "musicbrainz";
      };

      containers = lib.mapAttrs (
        name: container:
        let
          dependencies = map (dependency: "${dependency}.service") (container.dependsOn or [ ]);
        in
        {
          uid = cfg.user.uid;
          autoStart = true;
          unitConfig = {
            Requires = dependencies;
            After = dependencies ++ [ "network-online.target" ];
            Wants = [ "network-online.target" ];
            StartLimitIntervalSec = 0;
          };
          serviceConfig = {
            Restart = "always";
            RestartSec = "10s";
            TimeoutStartSec = "15min";
            TimeoutStopSec = "150s";
          };
          containerConfig = container.containerConfig // {
            ContainerName = name;
            Network = "musicbrainz.network";
          };
        }
      ) containers;
    };

    systemd.services.musicbrainz-bootstrap = lib.recursiveUpdate jobService {
      description = "Import the MusicBrainz database and search indexes";
      wantedBy = [ "multi-user.target" ];
      startLimitIntervalSec = 0;
      unitConfig.ConditionPathExists = "!${convergedMarker}";
      serviceConfig = {
        Type = "exec";
        ExecStart = reconcile;
        Restart = "on-failure";
        RestartSec = "5min";
      };
    };

    systemd.services.musicbrainz-search-refresh = lib.recursiveUpdate jobService {
      description = "Reload MusicBrainz search indexes from the latest published backups";
      serviceConfig = {
        Type = "oneshot";
        ExecStart = reconcile;
      };
    };

    systemd.timers.musicbrainz-search-refresh = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = "weekly";
        Persistent = true;
        RandomizedDelaySec = "6h";
      };
    };

    systemd.services.musicbrainz-replication = lib.recursiveUpdate jobService {
      description = "Apply MusicBrainz replication packets";
      serviceConfig = {
        Type = "oneshot";
        ExecStart = replicate;
      };
    };

    systemd.timers.musicbrainz-replication = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = "hourly";
        Persistent = true;
        RandomizedDelaySec = "5min";
      };
    };

    modules.services.onepassword-systemd-credentials.consumers.musicbrainz-replication = {
      metabrainz-access-token = cfg.replicationToken;
    };

    site.gatus.heartbeats = {
      musicbrainz-replication = {
        service = "musicbrainz-replication";
        name = "MusicBrainz Replication";
        group = config.site.gatus.groups.media;
        interval = "3h";
      };
      musicbrainz-search-refresh = {
        service = "musicbrainz-search-refresh";
        name = "MusicBrainz Search Refresh";
        group = config.site.gatus.groups.media;
        interval = "192h";
      };
    };

    site.gatus.endpoints = [
      {
        name = "MusicBrainz";
        group = config.site.gatus.groups.media;
        url = "https://${cfg.domain}/";
      }
    ];

    modules.services.caddy.routes.musicbrainz = {
      publicHost = cfg.domain;
      inherit (cfg) allowedRemoteIPs;
      upstream = "http://127.0.0.1:${toString cfg.ports.http}";
    };
  };
}

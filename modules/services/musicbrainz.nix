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
  pgdataMarker = "${pgdataDir}/.musicbrainz-imported";
  solrLoaded = "${solrDir}/musicbrainz-loaded-backup";
  solrLoadedInContainer = "/var/solr/musicbrainz-loaded-backup";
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
      Exec = "start-musicbrainz-solrcloud";
      StopTimeout = 120;
      Environment = [
        "SOLR_HOST=search"
        "SOLR_HEAP=${cfg.memory.solrHeap}"
        "LOG4J_FORMAT_MSG_NO_LOOKUPS=true"
      ];
      Volume = [
        "${dbDumpDir}:/media/dbdump:ro"
        "${solrDir}:/var/solr"
        "${solrDumpDir}:/var/cache/musicbrainz/solr-backups"
      ];
      HealthCmd = "test ! -e /var/solr/data/musicbrainz-solrcloud-first-run && curl -fsS -o /dev/null http://localhost:8983/solr/admin/info/system";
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
        RunInit = true;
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

  queryMirror = "podman exec musicbrainz-db psql -U musicbrainz -d musicbrainz_db -v ON_ERROR_STOP=1 -tAc";
  clearDumps = dir: "find ${dir} -mindepth 1 ! -name '.for-*-use' -delete";
  replicationMaxAge = "4 hours";

  searchCollections = [
    "annotation"
    "area"
    "artist"
    "cdstub"
    "event"
    "instrument"
    "label"
    "place"
    "recording"
    "release"
    "release-group"
    "series"
    "tag"
    "url"
    "work"
  ];

  loadSearchIndexes = pkgs.writeText "musicbrainz-load-search-indexes.sh" ''
    set -euo pipefail
    shopt -s inherit_errexit
    solr=http://localhost:8983/solr
    dumps=/var/cache/musicbrainz/solr-backups
    backups=/var/solr/data/backups
    base=''${MUSICBRAINZ_BASE_DOWNLOAD_URL:-https://data.metabrainz.org/pub/musicbrainz}
    expected=(${lib.escapeShellArgs searchCollections})

    collections() { curl -fsS "$solr/admin/collections?$1"; }

    aliased_replicas_active() {
      collections action=CLUSTERSTATUS | jq -e '.cluster as $k
        | [($k.aliases // {})[] | split(",")[] | $k.collections[.]?.shards[]?.replicas[]?
          | select(.state != "active" or (.node_name | IN($k.live_nodes[]) | not))]
        | length == 0' >/dev/null
    }

    await_restore() {
      local state
      while :; do
        state=$(collections "action=REQUESTSTATUS&requestid=restore-$1" | jq -er .status.state)
        case $state in
          submitted | running) sleep 5 ;;
          *)
            echo "$state"
            return
            ;;
        esac
      done
    }

    serving_documents() {
      local c=$1 target=$2 aliases names
      aliases=$(collections action=LISTALIASES)
      names=$(collections action=LIST)
      if jq -e --arg c "$c" --arg t "$target" '.aliases[$c] == $t' <<<"$aliases" >/dev/null &&
        jq -e --arg t "$target" 'any(.collections[]; . == $t)' <<<"$names" >/dev/null; then
        curl -fsS "$solr/$target/select?q.alt=*:*&rows=0" | jq -er .response.numFound
      else
        echo 0
      fi
    }

    restore() {
      local c=$1 target=$2 aliases names state documents
      aliases=$(collections action=LISTALIASES)
      if jq -e --arg c "$c" --arg t "$target" '.aliases[$c] == $t' <<<"$aliases" >/dev/null; then
        collections "action=DELETEALIAS&name=$c" >/dev/null
      fi
      names=$(collections action=LIST)
      if jq -e --arg t "$target" 'any(.collections[]; . == $t)' <<<"$names" >/dev/null; then
        collections "action=DELETE&name=$target" >/dev/null
      fi
      tar -x --zstd -f "$dumps/$c.tar.zst" -C "$backups" "$c/$c"
      collections "action=RESTORE&collection=$target&name=$c&location=$backups&replicationFactor=1&async=restore-$c" >/dev/null
      state=$(await_restore "$c")
      rm -rf "''${backups:?}/$c"
      documents=$(curl -fsS "$solr/$target/select?q.alt=*:*&rows=0" | jq -er .response.numFound)
      if [ "$state" != completed ] || [ "$documents" -eq 0 ]; then
        echo "Solr restore of $c into $target ended as $state with $documents documents" >&2
        return 1
      fi
      names=$(collections action=LIST)
      if jq -e --arg c "$c" 'any(.collections[]; . == $c)' <<<"$names" >/dev/null; then
        collections "action=DELETE&name=$c" >/dev/null
      fi
      collections "action=CREATEALIAS&name=$c&collections=$target" >/dev/null
    }

    for attempt in $(seq 60); do
      aliased_replicas_active && break
      if [ "$attempt" -eq 60 ]; then
        echo "Solr replicas behind the aliases did not become active" >&2
        exit 1
      fi
      sleep 5
    done

    for c in "''${expected[@]}"; do
      await_restore "$c" >/dev/null
    done
    collections "action=DELETESTATUS&flush=true" >/dev/null

    generation=$(wget -qO- "$base/data/solr-backups/LATEST")
    missing=()
    for c in "''${expected[@]}"; do
      documents=$(serving_documents "$c" "''${c}_$generation")
      if [ "$documents" -eq 0 ]; then
        missing+=("$c")
      fi
    done

    if [ "''${#missing[@]}" -gt 0 ]; then
      rm -f ${solrLoadedInContainer}
      ${clearDumps "\"$dumps\""}
      fetch-backup-archives
      fetched=$(cat "$dumps/LATEST")
      if [ "$fetched" != "$generation" ]; then
        generation=$fetched
        missing=("''${expected[@]}")
      fi
      rm -rf "$backups"
      mkdir -p "$backups"
      for c in "''${missing[@]}"; do
        restore "$c" "''${c}_$generation"
      done
    fi

    names=$(collections action=LIST)
    for c in "''${expected[@]}"; do
      jq -r --arg prefix "''${c}_" --arg target "''${c}_$generation" \
        '.collections[] | select(startswith($prefix) and . != $target)' <<<"$names" |
        while read -r retired; do
          collections "action=DELETE&name=$retired" >/dev/null
        done
    done
    echo "$generation" > ${solrLoadedInContainer}
    remove-backup-archives
  '';

  reconcile = pkgs.writeShellScript "musicbrainz-reconcile" ''
    set -euo pipefail
    if [ ! -e ${pgdataMarker} ]; then
      systemctl --user stop musicbrainz-db.service
      podman unshare find ${pgdataDir} -mindepth 1 -delete
      systemctl --user start musicbrainz.service
      podman exec musicbrainz ${clearDumps "/media/dbdump"}
      podman exec musicbrainz createdb.sh -fetch
      imported=$(${queryMirror} "SELECT current_replication_sequence IS NOT NULL
        AND EXISTS (SELECT 1 FROM musicbrainz.recording) FROM musicbrainz.replication_control")
      if [ "$imported" != t ]; then
        echo "MusicBrainz import finished without data or a replication sequence" >&2
        exit 1
      fi
      podman exec musicbrainz ${clearDumps "/media/dbdump"}
      touch ${pgdataMarker}
    fi
    systemctl --user start musicbrainz-search.service
    podman exec musicbrainz-search flock /tmp/musicbrainz-search-load.lock \
      bash -c "$(<${loadSearchIndexes})"
  '';

  reconcileExclusively = "${pkgs.util-linux}/bin/flock --close /run/user/${uid}/musicbrainz-reconcile.lock ${reconcile}";

  replicate = pkgs.writeShellScript "musicbrainz-replicate" ''
    set -euo pipefail
    install -m 0400 "$CREDENTIALS_DIRECTORY/metabrainz-access-token" \
      ${secretsDir}/metabrainz_access_token.new
    mv -f ${secretsDir}/metabrainz_access_token.new ${secretsDir}/metabrainz_access_token
    podman exec musicbrainz bash -c 'cd /musicbrainz-server && exec carton exec -- ./admin/replication/LoadReplicationChanges'
    state=$(${queryMirror} "SELECT current_replication_sequence, last_replication_date,
      now() - last_replication_date < interval '${replicationMaxAge}' FROM musicbrainz.replication_control")
    echo "replication_control: $state"
    if [ "''${state##*|}" != t ]; then
      echo "MusicBrainz replication is older than ${replicationMaxAge}" >&2
      exit 1
    fi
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
        default = "docker.io/metabrainz/mb-solr:4.1.1@sha256:f0f0a45a3e116434f770d9a509e73115113e93cd26fbcf8a20734e385b799217";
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

    modules.services.podman.enable = true;

    modules.motd.units = [
      config.systemd.timers.musicbrainz-replication.name
      config.systemd.timers.musicbrainz-search-refresh.name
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
      unitConfig.ConditionPathExists = [
        "|!${pgdataMarker}"
        "|!${solrLoaded}"
      ];
      serviceConfig = {
        Type = "exec";
        ExecStart = reconcileExclusively;
        Restart = "on-failure";
        RestartSec = "5min";
      };
    };

    systemd.services.musicbrainz-search-refresh = lib.recursiveUpdate jobService {
      description = "Reload MusicBrainz search indexes from the latest published backups";
      serviceConfig = {
        Type = "oneshot";
        ExecStart = reconcileExclusively;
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
      unitConfig.ConditionPathExists = pgdataMarker;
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
      {
        name = "MusicBrainz Search";
        group = config.site.gatus.groups.media;
        url = "https://${cfg.domain}/ws/2/artist?query=arid:b10bbbfc-cf9e-42e0-be17-e2c3e1d2600d&fmt=json";
        conditions = [
          "[STATUS] == 200"
          "[BODY].count == 1"
        ];
      }
    ];

    modules.services.caddy.routes.musicbrainz = {
      publicHost = cfg.domain;
      inherit (cfg) allowedRemoteIPs;
      upstream = "http://127.0.0.1:${toString cfg.ports.http}";
    };
  };
}

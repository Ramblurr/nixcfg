{
  config,
  lib,
  pkgs,
  utils,
  ...
}:

let
  cfg = config.modules.services.subwave;
  onepassword = config.modules.services.onepassword-systemd-credentials;
  envFile = "/run/subwave-env/subwave.env";
  stateDir = "${cfg.dataDir}/state";
  mediaPath = "/mnt/mali/${cfg.mediaNfsShare}";
  musicPath = "${mediaPath}/${cfg.musicSubdir}";
  cachePath = "/mnt/mali/${cfg.cacheNfsShare}";
  hasCache = cfg.cacheNfsShare != null;
  nfsPaths = [ mediaPath ] ++ lib.optional hasCache cachePath;
  nfsMountUnits = map (path: "${utils.escapeSystemdPath path}.mount") nfsPaths;
  maliAddress = lib.my.cidrToIp config.repo.secrets.global.nodes.mali.dataCIDR;
  allSecrets = cfg.secrets // cfg.extraSecrets;
  ports = [
    cfg.ports.web
    cfg.ports.controller
    cfg.ports.icecast
  ];
  streamPaths = "/stream.mp3 /stream.opus /stream.flac /stream.aac";
  stemsEnvironment = lib.optional hasCache "SUBWAVE_STEMS_DIR=/var/sub-wave-stems";
  cacheVolumes = lib.optionals hasCache [
    "${cachePath}/stems:/var/sub-wave-stems:rw"
    "${cachePath}/transitions:/var/sub-wave/transitions:rw"
  ];
  restartPolicy = {
    Restart = "always";
    RestartSec = "5s";
  };
  mountChecks = map (path: "${pkgs.util-linux}/bin/mountpoint -q ${path}") nfsPaths;
  stationUnit = dependencies: {
    Requires = dependencies;
    After = dependencies ++ [ "network-online.target" ];
    Wants = [ "network-online.target" ];
    StartLimitIntervalSec = 0;
  };
in
{
  options.modules.services.subwave = {
    enable = lib.mkEnableOption "SUB/WAVE AI radio station";

    domain = lib.mkOption {
      type = lib.types.str;
      example = "radio.example.com";
      description = "Public hostname of the station, also baked into SITE_URL.";
    };

    allowedRemoteIPs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Peer IP addresses or CIDRs admitted by the Caddy route; empty admits everyone.";
    };

    dataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/subwave";
      description = "Home of the rootless service user, holding Podman storage and station state.";
    };

    zfsDataset = lib.mkOption {
      type = lib.types.str;
      default = "rpool/encrypted/safe/svc/subwave";
      description = "ZFS dataset mounted at dataDir.";
    };

    user = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "subwave";
        description = "User that owns and runs the rootless SUB/WAVE Quadlets.";
      };

      uid = lib.mkOption {
        type = lib.types.int;
        default = 3025;
        description = "UID of the rootless SUB/WAVE service user.";
      };
    };

    group = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "subwave";
        description = "Primary group of the SUB/WAVE service user.";
      };

      gid = lib.mkOption {
        type = lib.types.int;
        default = 3025;
        description = "GID of the SUB/WAVE service group.";
      };
    };

    ports = {
      web = lib.mkOption {
        type = lib.types.port;
        default = 10023;
        description = "Loopback port for the Next.js web UI.";
      };

      controller = lib.mkOption {
        type = lib.types.port;
        default = 10024;
        description = "Loopback port for the controller API.";
      };

      icecast = lib.mkOption {
        type = lib.types.port;
        default = 10025;
        description = "Loopback port for the Icecast stream mounts.";
      };
    };

    mediaNfsShare = lib.mkOption {
      type = lib.types.str;
      example = "tank2/media";
      description = "Mali NFS share holding the music library, mounted at /mnt/mali/<share>.";
    };

    musicSubdir = lib.mkOption {
      type = lib.types.str;
      default = "music";
      description = "Music library directory inside mediaNfsShare, mounted read-only at the same path.";
    };

    cacheNfsShare = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "fast/services/subwave-cache";
      description = ''
        Optional Mali NFS share for the stem, transition and analyzer scratch
        cache. It must contain stems, transitions and analyze-tmp directories.
        When null the cache stays in the station state directory. The
        transitions directory is shared by every station, so multi-station
        transition rendering is not supported with this share.
      '';
    };

    navidromeUrl = lib.mkOption {
      type = lib.types.str;
      default = "http://host.containers.internal:4533";
      description = "Navidrome URL as seen from the controller container.";
    };

    analyzer = {
      url = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        example = "http://10.0.0.10:4084";
        description = "Remote acoustic-analysis sidecar URL; null leaves ANALYZE_URL unset.";
      };

      concurrency = lib.mkOption {
        type = lib.types.ints.positive;
        default = 2;
        description = "Concurrent analysis requests sent to the remote analyzer.";
      };

      maxDownloadBytes = lib.mkOption {
        type = lib.types.ints.positive;
        default = 1024 * 1024 * 1024;
        description = ''
          Bytes of each track fetched for analysis (ANALYZE_MAX_BYTES). Upstream
          defaults to 12 MiB, which leaves the outro of most FLACs unmeasured.
          Keep equal to modules.services.subwave-analyzer.maxDownloadBytes.
        '';
      };
    };

    images = {
      broadcast = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "ghcr.io/perminder-klair/subwave-broadcast:1.34.0@sha256:d55e4114b7b5a390607b8758a8478a5299563e94f128be40702d8148e6a99552";
        description = "Icecast and Liquidsoap broadcast image.";
      };

      controller = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "ghcr.io/perminder-klair/subwave-controller:1.34.0@sha256:2713f38da587ae744c0a7baf9c93ba7a61648899cf926c6c5d64c7d4ffcc81c0";
        description = "Controller image.";
      };

      web = lib.mkOption {
        type = lib.types.str;
        # renovate: docker-image
        default = "ghcr.io/perminder-klair/subwave-web:1.34.0@sha256:c4f049e01d12c263fa4121acbbb7d60fc6eb2f6216be2f16ab193bb77756368c";
        description = "Next.js web UI image.";
      };
    };

    secrets = lib.mkOption {
      type = lib.types.attrsOf (lib.types.strMatching "^op://.+");
      default = {
        ADMIN_USER = "op://home-ops-prod/subwave/admin-user";
        ADMIN_PASS = "op://home-ops-prod/subwave/admin-pass";
        NAVIDROME_USER = "op://home-ops-prod/subwave/navidrome-user";
        NAVIDROME_PASS = "op://home-ops-prod/subwave/navidrome-pass";
        ELEVENLABS_API_KEY = "op://home-ops-prod/subwave/elevenlabs-api-key";
      };
      description = "Controller environment variables mapped to op:// references.";
    };

    extraSecrets = lib.mkOption {
      type = lib.types.attrsOf (lib.types.strMatching "^op://.+");
      default = { };
      example = {
        OPENAI_API_KEY = "op://home-ops-prod/subwave/openai-api-key";
      };
      description = "Additional secret environment variables merged over secrets.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = onepassword.enable;
        message = "SUB/WAVE credentials require the 1Password systemd credential provider.";
      }
      {
        assertion = builtins.length ports == builtins.length (lib.unique ports);
        message = "SUB/WAVE web, controller and icecast ports must be different.";
      }
      {
        assertion = lib.all (image: lib.hasInfix "@sha256:" image) (builtins.attrValues cfg.images);
        message = "SUB/WAVE images must be pinned by digest.";
      }
      {
        assertion = lib.all (name: builtins.match "[A-Za-z_][A-Za-z0-9_]*" name != null) (
          builtins.attrNames allSecrets
        );
        message = "SUB/WAVE secret names must be valid environment variable names.";
      }
    ];

    users.users.${cfg.user.name} = {
      inherit (cfg.user) name;
      inherit (cfg.user) uid;
      isNormalUser = true;
      group = cfg.group.name;
      extraGroups = [ "media" ];
      home = cfg.dataDir;
      createHome = false;
      shell = pkgs.shadow;
      linger = true;
      autoSubUidGidRange = true;
    };

    users.groups.${cfg.group.name} = {
      inherit (cfg.group) name;
      inherit (cfg.group) gid;
    };

    modules.zfs.datasets = {
      properties.${cfg.zfsDataset} = {
        mountpoint = cfg.dataDir;
        "com.sun:auto-snapshot" = "false";
      };
      services.${cfg.zfsDataset} = [ "user@${toString cfg.user.uid}" ];
    };

    systemd.tmpfiles.rules = [
      "d '${cfg.dataDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "d '${stateDir}' - ${cfg.user.name} ${cfg.group.name} - -"
      "d '${stateDir}/logs' - ${cfg.user.name} ${cfg.group.name} - -"
    ];

    fileSystems = lib.genAttrs nfsPaths (path: {
      device = "${maliAddress}:/mnt/${lib.removePrefix "/mnt/mali/" path}";
      fsType = "nfs";
    });

    systemd.services."user@${toString cfg.user.uid}" = {
      overrideStrategy = "asDropin";
      restartIfChanged = false;
      wants = nfsMountUnits;
      after = nfsMountUnits;
    };

    modules.services.onepassword-systemd-credentials.consumers.subwave-env-setup = allSecrets;

    systemd.services.subwave-env-setup = {
      description = "Prepare SUB/WAVE environment from 1Password credentials";
      wantedBy = [ "multi-user.target" ];
      wants = [ "user@${toString cfg.user.uid}.service" ];
      after = [ "user@${toString cfg.user.uid}.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        RuntimeDirectory = "subwave-env";
        RuntimeDirectoryPreserve = "yes";
        UMask = "0077";
        Restart = "on-failure";
        RestartSec = "30s";
      };
      script = ''
        ${lib.concatMapStrings (name: ''
          cred="$CREDENTIALS_DIRECTORY/${name}"
          if [ "$(wc -c < "$cred")" -ne "$(LC_ALL=C tr -d '\n\r\0' < "$cred" | wc -c)" ]; then
            printf '%s must be a single line\n' ${name} >&2
            exit 1
          fi
        '') (builtins.attrNames allSecrets)}
        : > ${envFile}.tmp
        ${lib.concatMapStrings (name: ''
          printf '%s=' ${name} >> ${envFile}.tmp
          cat "$CREDENTIALS_DIRECTORY/${name}" >> ${envFile}.tmp
          printf '\n' >> ${envFile}.tmp
        '') (builtins.attrNames allSecrets)}
        chown ${cfg.user.name}:${cfg.group.name} ${envFile}.tmp
        chmod 0400 ${envFile}.tmp
        mv -f ${envFile}.tmp ${envFile}
        ${config.systemd.package}/bin/systemctl \
          --machine=${cfg.user.name}@.host --user restart \
          subwave-controller.service subwave-web.service
      '';
    };

    virtualisation.quadlet = {
      enable = true;

      networks.subwave = {
        uid = cfg.user.uid;
        autoStart = true;
        networkConfig.NetworkName = "subwave";
      };

      containers = {
        subwave-broadcast = {
          uid = cfg.user.uid;
          autoStart = true;
          unitConfig = stationUnit [ ];
          serviceConfig = restartPolicy // {
            ExecStartPre = mountChecks;
          };
          containerConfig = {
            Image = cfg.images.broadcast;
            ContainerName = "subwave-broadcast";
            Network = "subwave.network";
            NetworkAlias = [ "broadcast" ];
            GroupAdd = [ "keep-groups" ];
            PublishPort = [ "127.0.0.1:${toString cfg.ports.icecast}:7702" ];
            Environment = [ "TZ=Europe/Berlin" ] ++ stemsEnvironment;
            Volume = [
              "${stateDir}:/var/sub-wave:rw"
              "${stateDir}/logs:/var/log/liquidsoap:rw"
              "${musicPath}:${musicPath}:ro"
            ]
            ++ cacheVolumes;
            HealthCmd = "curl -fsS http://localhost:7702/status-json.xsl > /dev/null";
            HealthInterval = "5s";
            HealthTimeout = "3s";
            HealthRetries = 12;
            HealthStartPeriod = "15s";
            Notify = "healthy";
          };
        };

        subwave-controller = {
          uid = cfg.user.uid;
          autoStart = true;
          unitConfig = stationUnit [ "subwave-broadcast.service" ];
          serviceConfig = restartPolicy // {
            ExecStartPre = [ "${pkgs.coreutils}/bin/test -r ${envFile}" ] ++ mountChecks;
          };
          containerConfig = {
            Image = cfg.images.controller;
            ContainerName = "subwave-controller";
            Network = "subwave.network";
            NetworkAlias = [ "controller" ];
            GroupAdd = [ "keep-groups" ];
            PublishPort = [ "127.0.0.1:${toString cfg.ports.controller}:7701" ];
            RunInit = true;
            EnvironmentFile = [ envFile ];
            Environment = [
              "NODE_ENV=production"
              "TZ=Europe/Berlin"
              "STATE_DIR=/var/sub-wave"
              "SOUNDS_DIR=/sounds"
              "NAVIDROME_URL=${cfg.navidromeUrl}"
              "MUSIC_LIBRARY_PATH=${musicPath}"
            ]
            ++ lib.optionals (cfg.analyzer.url != null) [
              "ANALYZE_URL=${cfg.analyzer.url}"
              "ANALYZE_CONCURRENCY=${toString cfg.analyzer.concurrency}"
              "ANALYZE_MAX_BYTES=${toString cfg.analyzer.maxDownloadBytes}"
            ]
            ++ stemsEnvironment;
            Volume = [
              "${stateDir}:/var/sub-wave:rw"
              "${musicPath}:${musicPath}:ro"
            ]
            ++ cacheVolumes
            ++ lib.optional hasCache "${cachePath}/analyze-tmp:/var/sub-wave/analyze-tmp:rw";
            HealthCmd = "curl -fsS http://localhost:7701/health > /dev/null";
            HealthInterval = "10s";
            HealthTimeout = "5s";
            HealthRetries = 6;
            HealthStartPeriod = "20s";
            Notify = "healthy";
          };
        };

        subwave-web = {
          uid = cfg.user.uid;
          autoStart = true;
          unitConfig = stationUnit [ "subwave-controller.service" ];
          serviceConfig = restartPolicy;
          containerConfig = {
            Image = cfg.images.web;
            ContainerName = "subwave-web";
            Network = "subwave.network";
            PublishPort = [ "127.0.0.1:${toString cfg.ports.web}:7700" ];
            RunInit = true;
            Environment = [
              "NODE_ENV=production"
              "SUBWAVE_HOMEPAGE=player"
              "SITE_URL=https://${cfg.domain}"
              "CONTROLLER_INTERNAL_URL=http://subwave-controller:7701"
            ];
          };
        };
      };
    };

    modules.services.caddy.routes.subwave = {
      publicHost = cfg.domain;
      inherit (cfg) allowedRemoteIPs;
      handlerConfig = ''
        header {
          -Server
          X-Content-Type-Options nosniff
          Referrer-Policy strict-origin-when-cross-origin
          X-Frame-Options SAMEORIGIN
        }

        handle /api/listener-auth* {
          respond 404
        }

        @subwave_streams path ${streamPaths}
        handle @subwave_streams {
          @subwave_stream_token query auth=*
          @subwave_stream_element {
            header Sec-Fetch-Dest audio
            header Sec-Fetch-Dest video
            header Sec-Fetch-Site same-origin
          }
          header @subwave_stream_token -WWW-Authenticate
          header @subwave_stream_element -WWW-Authenticate

          reverse_proxy 127.0.0.1:${toString cfg.ports.icecast} {
            flush_interval -1
            transport http {
              read_buffer 16KB
              response_header_timeout 30s
              dial_timeout 5s
            }
          }
        }

        @subwave_listen path /listen.pls /listen.m3u
        handle @subwave_listen {
          reverse_proxy 127.0.0.1:${toString cfg.ports.controller}
        }

        handle_path /api/* {
          reverse_proxy 127.0.0.1:${toString cfg.ports.controller}
        }

        handle {
          reverse_proxy 127.0.0.1:${toString cfg.ports.web}
        }

        @subwave_compressible not path ${streamPaths}
        encode @subwave_compressible gzip zstd
      '';
    };

    site.gatus.endpoints = [
      {
        name = "SUB/WAVE";
        group = config.site.gatus.groups.media;
        url = "https://${cfg.domain}/api/health";
      }
    ];
  };
}

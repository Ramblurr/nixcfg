{
  config,
  lib,
  utils,
  ...
}:
let
  cfg = config.modules.services.subwave-analyzer;
  cacheMountPath = "/mnt/mali/${cfg.cacheNfsShare}";
  cacheMountUnits = lib.optionals (cfg.cacheNfsShare != null) [
    "${utils.escapeSystemdPath cacheMountPath}.mount"
  ];
  cdiGenerator = "nvidia-container-toolkit-cdi-generator.service";
  firewallSources = lib.concatStringsSep ", " cfg.allowedIPv4Ranges;
  healthUrl = "http://${cfg.listenAddress}:${toString cfg.port}/health";
  healthCheck = "import json, sys, urllib.request; d = json.load(urllib.request.urlopen('${healthUrl}', timeout=4)); sys.exit(0 if d.get('ok') and d.get('analyze_loaded') and 'analyze' in (d.get('engines') or []) else 1)";
in
{
  options.modules.services.subwave-analyzer = {
    enable = lib.mkEnableOption "the SUB/WAVE CUDA analyzer";

    image = lib.mkOption {
      type = lib.types.str;
      # renovate: docker-image
      default = "ghcr.io/perminder-klair/subwave-analyzer-cuda:1.34.0@sha256:a0874a8800574d2291371773360632242548f38893171856441b086145e1c8e1";
      description = "Digest-pinned SUB/WAVE CUDA analyzer OCI image.";
    };

    dataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/subwave-analyzer";
      description = "Persistent directory used for the Hugging Face model weights cache.";
    };

    gpuDevice = lib.mkOption {
      type = lib.types.str;
      default = "nvidia.com/gpu=0";
      description = "NVIDIA CDI device identifier exposed to the container.";
    };

    listenAddress = lib.mkOption {
      type = lib.types.str;
      description = "Host address on which the analyzer HTTP API listens.";
    };

    listenInterface = lib.mkOption {
      type = lib.types.str;
      description = "Network interface from which analyzer traffic is accepted.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 4084;
      description = "Host port on which the analyzer HTTP API listens.";
    };

    allowedIPv4Ranges = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      description = "IPv4 CIDRs allowed to reach the analyzer port.";
    };

    autoStart = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Whether to start the analyzer automatically at boot.";
    };

    concurrency = lib.mkOption {
      type = lib.types.ints.positive;
      default = 2;
      description = "Number of analysis jobs the worker runs at once.";
    };

    maxDownloadBytes = lib.mkOption {
      type = lib.types.ints.positive;
      default = 1024 * 1024 * 1024;
      description = ''
        Bytes of each track the worker fetches itself (ANALYZE_MAX_BYTES).
        Keep equal to modules.services.subwave.analyzer.maxDownloadBytes.
      '';
    };

    idleUnloadSeconds = lib.mkOption {
      type = lib.types.ints.unsigned;
      default = 300;
      description = "Idle seconds before models are dropped from VRAM; 0 keeps them resident.";
    };

    recycleIdleSeconds = lib.mkOption {
      type = lib.types.ints.unsigned;
      default = 3600;
      description = "Idle seconds before the heavy worker process is recycled.";
    };

    cacheNfsShare = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "fast/services/subwave-cache";
      description = "Mali NFS share holding the shared stems, transitions and analyze-tmp directories.";
    };

    resources = {
      cpus = lib.mkOption {
        type = lib.types.ints.positive;
        default = 4;
        description = "Container CPU limit.";
      };

      memory = lib.mkOption {
        type = lib.types.str;
        default = "12g";
        description = "Container system-memory limit accepted by Podman.";
      };

      pids = lib.mkOption {
        type = lib.types.ints.positive;
        default = 512;
        description = "Container process limit.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    modules.motd.units = [ config.systemd.services.podman-subwave-analyzer.name ];

    assertions = [
      {
        assertion = lib.hasInfix "@sha256:" cfg.image;
        message = "modules.services.subwave-analyzer.image must be pinned by digest";
      }
      {
        assertion = lib.hasPrefix "/" cfg.dataDir;
        message = "modules.services.subwave-analyzer.dataDir must be an absolute path";
      }
      {
        assertion = lib.hasPrefix "nvidia.com/gpu=" cfg.gpuDevice;
        message = "modules.services.subwave-analyzer.gpuDevice must be an NVIDIA CDI identifier";
      }
      {
        assertion = cfg.listenAddress != "0.0.0.0" && cfg.listenAddress != "::";
        message = "modules.services.subwave-analyzer.listenAddress must not be a wildcard";
      }
      {
        assertion = cfg.allowedIPv4Ranges != [ ];
        message = "modules.services.subwave-analyzer.allowedIPv4Ranges must not be empty";
      }
    ];

    hardware.nvidia-container-toolkit.enable = true;

    virtualisation = {
      podman.enable = true;
      oci-containers = {
        backend = "podman";
        containers.subwave-analyzer = {
          inherit (cfg) autoStart image;
          devices = [ cfg.gpuDevice ];
          networks = [ "host" ];
          cmd = [
            "/opt/server/venv/bin/uvicorn"
            "server:app"
            "--host"
            cfg.listenAddress
            "--port"
            (toString cfg.port)
          ];
          volumes = [
            "${cfg.dataDir}:/opt/analyzer/hf-cache:rw"
          ]
          ++ lib.optionals (cfg.cacheNfsShare != null) [
            "${cacheMountPath}/stems:/var/sub-wave-stems:rw"
            "${cacheMountPath}/transitions:/var/sub-wave/transitions:rw"
            "${cacheMountPath}/analyze-tmp:/var/sub-wave/analyze-tmp:rw"
          ];
          environment = {
            ANALYZE_DEVICE = "cuda";
            ANALYZE_CONCURRENCY = toString cfg.concurrency;
            ANALYZE_MAX_BYTES = toString cfg.maxDownloadBytes;
            ANALYZE_IDLE_UNLOAD_S = toString cfg.idleUnloadSeconds;
            ANALYZE_RECYCLE_IDLE_S = toString cfg.recycleIdleSeconds;
          }
          // lib.optionalAttrs (cfg.cacheNfsShare != null) {
            SUBWAVE_STEMS_DIR = "/var/sub-wave-stems";
          };
          podman.sdnotify = "healthy";
          extraOptions = [
            "--cpus=${toString cfg.resources.cpus}"
            "--memory=${cfg.resources.memory}"
            "--pids-limit=${toString cfg.resources.pids}"
            "--health-cmd=/opt/server/venv/bin/python -c \"${healthCheck}\""
            "--health-interval=30s"
            "--health-timeout=5s"
            "--health-start-period=2m"
            "--health-retries=3"
            "--health-on-failure=kill"
          ];
        };
      };
    };

    environment.persistence."/persist".directories = lib.mkIf config.modules.impermanence.enable [
      cfg.dataDir
    ];

    systemd.tmpfiles.rules = [ "d ${cfg.dataDir} 0750 10001 10001 -" ];

    fileSystems = lib.mkIf (cfg.cacheNfsShare != null) {
      ${cacheMountPath} = {
        device = "${lib.my.cidrToIp config.repo.secrets.global.nodes.mali.dataCIDR}:/mnt/${cfg.cacheNfsShare}";
        fsType = "nfs";
      };
    };

    systemd.services.podman-subwave-analyzer = {
      after = [ cdiGenerator ] ++ cacheMountUnits;
      requires = [ cdiGenerator ];
      bindsTo = cacheMountUnits;
      unitConfig.RequiresMountsFor = [
        cfg.dataDir
      ]
      ++ lib.optionals (cfg.cacheNfsShare != null) [ cacheMountPath ];
      serviceConfig = {
        RestartSec = "10s";
        TimeoutStartSec = lib.mkForce "10m";
      };
    };

    networking.firewall.extraInputRules = ''
      iifname "${cfg.listenInterface}" ip saddr { ${firewallSources} } tcp dport ${toString cfg.port} accept comment "SUB/WAVE Analyzer"
    '';

    networking.nftables.tables.subwave-analyzer-guard = {
      family = "inet";
      content = ''
        chain input {
          type filter hook input priority filter - 1; policy accept;
          iifname "lo" accept
          iifname "${cfg.listenInterface}" ip saddr { ${firewallSources} } ip daddr ${cfg.listenAddress} tcp dport ${toString cfg.port} accept
          ip daddr ${cfg.listenAddress} tcp dport ${toString cfg.port} drop
        }
      '';
    };
  };
}

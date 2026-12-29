{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.hindsight-decision;
  stateDir = "/var/lib/hindsight-decision";
  firewallSources = lib.concatStringsSep ", " cfg.allowedIPv4Ranges;
in
{
  options.modules.services.hindsight-decision = {
    enable = lib.mkEnableOption "the hs-decide-1-flash decision model for Hindsight, on vLLM";

    package = lib.mkPackageOption pkgs "hindsight-decision" { };

    listenAddress = lib.mkOption {
      type = lib.types.str;
      description = "Host address on which the System One API and Prometheus metrics listen.";
    };

    listenInterface = lib.mkOption {
      type = lib.types.str;
      description = "Network interface from which this server's traffic is accepted.";
    };

    allowedIPv4Ranges = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      description = "IPv4 CIDRs allowed to reach the API and metrics port.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 4085;
      description = "Port serving POST /v1/systemone, GET /health and GET /metrics.";
    };

    apiKey = lib.mkOption {
      type = lib.types.str;
      default = "hindsight-decision";
      description = ''
        Bearer key vLLM checks on /v1 routes. Not a secret: Hindsight refuses a
        decision provider without a key, and the firewall is the access control.
        Hindsight's HINDSIGHT_API_DECISION_MODEL_API_KEY must match.
      '';
    };

    gpuMemoryUtilization = lib.mkOption {
      type = lib.types.numbers.between 0.01 1.0;
      description = ''
        Fraction of the GPU's memory vLLM plans for when it sizes the KV cache.
        It does not limit what PyTorch reserves while serving; see
        torchMemoryFraction.
      '';
    };

    torchMemoryFraction = lib.mkOption {
      type = lib.types.numbers.between 0.01 1.0;
      description = ''
        Hard cap on the memory PyTorch reserves, as a fraction of the GPU's.
        At the cap it releases cached memory, and requests fail if that is not
        enough. CUDA and vLLM hold about 3 GiB more outside PyTorch. The
        extensible KV cache is off because it overrides this cap.
      '';
    };

    maxModelLen = lib.mkOption {
      type = lib.types.ints.positive;
      default = 32768;
      description = ''
        Longest request in tokens. Hindsight's
        HINDSIGHT_API_DECISION_MODEL_MAX_REQUEST_TOKENS must stay below it.
      '';
    };

    extraArgs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "More `vllm serve` flags.";
    };
  };

  config = lib.mkIf cfg.enable {
    modules.motd.units = [ "hindsight-decision.service" ];

    assertions = [
      {
        assertion = cfg.listenAddress != "0.0.0.0" && cfg.listenAddress != "::";
        message = "modules.services.hindsight-decision.listenAddress must not be a wildcard";
      }
      {
        assertion = cfg.allowedIPv4Ranges != [ ];
        message = "modules.services.hindsight-decision.allowedIPv4Ranges must not be empty";
      }
    ];

    users.users.hindsight-decision = {
      isSystemUser = true;
      group = "hindsight-decision";
      home = stateDir;
    };
    users.groups.hindsight-decision = { };

    environment.persistence."/persist".directories = lib.mkIf config.modules.impermanence.enable [
      {
        directory = stateDir;
        user = "hindsight-decision";
        group = "hindsight-decision";
        mode = "0750";
      }
    ];

    systemd.services.hindsight-decision = {
      description = "hs-decide-1-flash decision model for Hindsight";
      wantedBy = [ "multi-user.target" ];
      wants = [ "network-online.target" ];
      after = [ "network-online.target" ];
      environment = {
        HOME = stateDir;
        XDG_CACHE_HOME = "${stateDir}/cache";
        HF_HUB_OFFLINE = "1";
        VLLM_NO_USAGE_STATS = "1";
        DO_NOT_TRACK = "1";
        PYTORCH_CUDA_ALLOC_CONF = "per_process_memory_fraction:${toString cfg.torchMemoryFraction}";
      };
      serviceConfig = {
        ExecStart = lib.escapeShellArgs (
          [
            (lib.getExe cfg.package)
            "serve"
            cfg.package.model
            "--served-model-name"
            "hs-decide-1-flash"
            "--host"
            cfg.listenAddress
            "--port"
            (toString cfg.port)
            "--api-key"
            cfg.apiKey
            "--gpu-memory-utilization"
            (toString cfg.gpuMemoryUtilization)
            "--max-model-len"
            (toString cfg.maxModelLen)
            "--no-enable-extensible-kv-cache"
          ]
          ++ cfg.extraArgs
        );
        User = "hindsight-decision";
        Group = "hindsight-decision";
        StateDirectory = "hindsight-decision";
        StateDirectoryMode = "0750";
        Restart = "on-failure";
        RestartSec = "10s";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
      };
    };

    networking.firewall.extraInputRules = ''
      iifname "${cfg.listenInterface}" ip saddr { ${firewallSources} } tcp dport ${toString cfg.port} accept comment "Hindsight decision model"
    '';

    networking.nftables.tables.hindsight-decision-guard = {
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

{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.kagi-search;
  engines = [
    "kagi"
    "kagi-summary"
    "kagi-extract"
  ];
in
{
  options.modules.services.kagi-search = {
    enable = lib.mkEnableOption "SearXNG-compatible search over the Kagi Search API";
    domain = lib.mkOption {
      type = lib.types.nonEmptyStr;
      example = "search.example.com";
      description = "Hostname of the Caddy route.";
    };
    port = lib.mkOption {
      type = lib.types.port;
      default = 10026;
      description = "Loopback listener port behind Caddy.";
    };
    allowedRemoteIPs = lib.mkOption {
      type = lib.types.nonEmptyListOf lib.types.nonEmptyStr;
      description = "Peer IP addresses or CIDRs admitted by the Caddy route.";
    };
    exemptAddresses = lib.mkOption {
      type = lib.types.listOf lib.types.nonEmptyStr;
      default = [ ];
      example = [ "10.0.0.5" ];
      description = "Exact client addresses, as Caddy sees them, that may search without the token.";
    };
    defaultEngine = lib.mkOption {
      type = lib.types.enum engines;
      default = "kagi-summary";
      description = "Engine used when a request names none with engines=.";
    };
    dailyCap = lib.mkOption {
      type = lib.types.ints.positive;
      default = 500;
      description = "Kagi calls per day, counted in memory; further searches return no results.";
    };
    llm = {
      url = lib.mkOption {
        type = lib.types.nullOr lib.types.nonEmptyStr;
        default = null;
        example = "https://llm.example.com/v1";
        description = "OpenAI-compatible API base URL for summaries; null disables summaries.";
      };
      model = lib.mkOption {
        type = lib.types.nonEmptyStr;
        default = "claude-haiku-5-5";
        description = "Chat model that writes summaries.";
      };
    };
    secrets = {
      kagiApiKey = lib.mkOption {
        type = lib.types.strMatching "^op://.+";
        description = "1Password reference of the Kagi Search API key.";
      };
      serviceToken = lib.mkOption {
        type = lib.types.strMatching "^op://.+";
        description = "1Password reference of the bearer token clients send.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = config.modules.services.onepassword-systemd-credentials.enable;
        message = "kagi-search credentials require the 1Password systemd credential provider.";
      }
    ];

    modules.motd.units = [ config.systemd.services.kagi-search.name ];

    modules.services.onepassword-systemd-credentials.consumers.kagi-search = {
      kagi-api-key = cfg.secrets.kagiApiKey;
      service-token = cfg.secrets.serviceToken;
    };

    modules.services.caddy.routes.kagi-search = {
      publicHost = cfg.domain;
      inherit (cfg) allowedRemoteIPs;
      upstream = "http://127.0.0.1:${toString cfg.port}";
      requestHeaders."X-Forwarded-For" = "{remote_host}";
      requestBodyMaxSize = "4KB";
    };

    systemd.services.kagi-search = {
      description = "SearXNG-compatible Kagi search";
      wantedBy = [ "multi-user.target" ];
      wants = [ "network-online.target" ];
      after = [ "network-online.target" ];
      environment = {
        BIND = "127.0.0.1";
        PORT = toString cfg.port;
        DEFAULT_ENGINE = cfg.defaultEngine;
        DAILY_CAP = toString cfg.dailyCap;
        EXEMPT_ADDRESSES = lib.concatStringsSep "," cfg.exemptAddresses;
        LLM_MODEL = cfg.llm.model;
      }
      // lib.optionalAttrs (cfg.llm.url != null) { LLM_URL = cfg.llm.url; };
      serviceConfig = {
        ExecStart = lib.getExe pkgs.kagi-search;
        DynamicUser = true;
        Restart = "on-failure";
        RestartSec = 5;
        SuccessExitStatus = 143;
        MemoryMax = "512M";
        TasksMax = 128;
        NoNewPrivileges = true;
        CapabilityBoundingSet = [ ];
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectKernelLogs = true;
        ProtectControlGroups = true;
        ProtectClock = true;
        ProtectHostname = true;
        ProtectProc = "invisible";
        ProcSubset = "pid";
        RestrictSUIDSGID = true;
        RestrictNamespaces = true;
        RestrictRealtime = true;
        LockPersonality = true;
        SystemCallArchitectures = "native";
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
        ];
      };
    };
  };
}

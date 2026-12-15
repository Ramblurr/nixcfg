{
  config,
  lib,
  pkgs,
  ...
}:

let
  cerebrasBaseUrl = "https://api.cerebras.ai/v1";
  sopsKey = secret: {
    type = "sops";
    inherit secret;
  };
  plainKey = value: {
    type = "plain";
    inherit value;
  };
  codexOAuth = {
    type = "codex-oauth";
  };
  onepasswordRef = reference: {
    type = "onepassword";
    inherit reference;
  };
  isOnepassword = value: builtins.isAttrs value && value.type == "onepassword";
  hetznerInference = "op://LLM/llm-hetzner-work-hindsight";
  cliproxyProfile = model: {
    provider = "openai";
    inherit model;
    key = plainKey "tailnet";
    baseUrl = cfg.cliproxy.url;
    maxConcurrent = null;
  };
  llmProfiles = {
    openai-gpt-5-mini = {
      provider = "openai";
      model = "gpt-5-mini";
      key = sopsKey "hindsight/openai-api-key";
      baseUrl = null;
      maxConcurrent = null;
    };

    "openai-gpt-4.1-nano" = {
      provider = "openai";
      model = "gpt-4.1-nano";
      key = sopsKey "hindsight/openai-api-key";
      baseUrl = null;
      maxConcurrent = null;
    };

    "openai-codex-gpt-5.4-mini" = {
      provider = "openai-codex";
      model = "gpt-5.4-mini";
      key = codexOAuth;
      baseUrl = null;
      maxConcurrent = null;
    };

    cerebras-gpt-oss-120b = {
      provider = "openai";
      model = "gpt-oss-120b";
      key = sopsKey "hindsight/cerebras-api-key";
      baseUrl = cerebrasBaseUrl;
      maxConcurrent = 2;
    };

    cerebras-gemma-4-31b = {
      provider = "openai";
      model = "gemma-4-31b";
      key = sopsKey "hindsight/cerebras-api-key";
      baseUrl = cerebrasBaseUrl;
      maxConcurrent = 2;
    };

    "gemini-3.1-flash-lite" = {
      provider = "gemini";
      model = "gemini-3.1-flash-lite";
      key = sopsKey "hindsight/gemini-api-key";
      baseUrl = null;
      maxConcurrent = null;
    };

    cliproxy-gpt-6-luna = cliproxyProfile "gpt-6-luna";
    "cliproxy-glm-5.3-flash" = cliproxyProfile "z-ai/glm-5.3-flash";

    hetzner-qwen4-35b-a3b = {
      provider = "openai";
      model = "Qwen/Qwen4-35B-A3B";
      key = onepasswordRef "${hetznerInference}/credential";
      baseUrl = onepasswordRef "${hetznerInference}/api-url";
      maxConcurrent = null;
    };
  };

  embeddingsProfiles = {
    openai-small = {
      provider = "openai";
      model = "text-embedding-3-small";
      modelEnvironment = "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL";
      key = sopsKey "hindsight/openai-api-key";
      baseUrl = null;
    };

    openai-large = {
      provider = "openai";
      model = "text-embedding-3-large";
      modelEnvironment = "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL";
      key = sopsKey "hindsight/openai-api-key";
      baseUrl = null;
    };

    openai-codex-small = {
      provider = "openai-codex";
      model = "text-embedding-3-small";
      modelEnvironment = "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL";
      key = codexOAuth;
      baseUrl = null;
    };

    openai-codex-large = {
      provider = "openai-codex";
      model = "text-embedding-3-large";
      modelEnvironment = "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL";
      key = codexOAuth;
      baseUrl = null;
    };

    "local-bge-small-en-v1.5" = {
      provider = "local";
      model = "BAAI/bge-small-en-v1.5";
      modelEnvironment = "HINDSIGHT_API_EMBEDDINGS_LOCAL_MODEL";
      key = null;
      baseUrl = null;
    };

    hetzner-bge-m3 = {
      provider = "openai";
      model = "BAAI/bge-m3";
      modelEnvironment = "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL";
      key = onepasswordRef "${hetznerInference}/credential";
      baseUrl = onepasswordRef "${hetznerInference}/api-url";
    };
  };

  cfg = config.modules.services.hindsight;
  retainLlmProfile = llmProfiles.${cfg.llm.retain.profile};
  llmOperations = {
    LLM = retainLlmProfile;
    RETAIN_LLM = retainLlmProfile;
    CONSOLIDATION_LLM =
      if cfg.llm.consolidation.profile == null then
        retainLlmProfile
      else
        llmProfiles.${cfg.llm.consolidation.profile};
    REFLECT_LLM = llmProfiles.${cfg.llm.reflect.profile};
  }
  // lib.optionalAttrs (cfg.llm.pageRefresh.profile != null) {
    MENTAL_MODEL_REFRESH_LLM = llmProfiles.${cfg.llm.pageRefresh.profile};
  };
  embeddingsProfile = embeddingsProfiles.${cfg.embeddings.profile};
  stagedEmbeddingsProfile = embeddingsProfiles.${cfg.embeddings.stagedProfile};
  inherit (cfg) decisionModel;
  decisionModelKey =
    if decisionModel.apiKeySecret != null then
      sopsKey decisionModel.apiKeySecret
    else if decisionModel.apiKey != null then
      plainKey decisionModel.apiKey
    else
      null;
  decisionModelEnvironment = lib.optionals (decisionModel.provider != null) (
    lib.mapAttrsToList (setting: value: "HINDSIGHT_API_DECISION_MODEL_${setting}=${toString value}") (
      lib.filterAttrs (_: value: value != null) {
        PROVIDER = decisionModel.provider;
        BASE_URL = decisionModel.baseUrl;
        MODEL = decisionModel.model;
        MAX_REQUEST_TOKENS = decisionModel.maxRequestTokens;
        TOKENIZER = decisionModel.tokenizer;
      }
    )
  );
  keyedProfiles = {
    EMBEDDINGS_OPENAI = embeddingsProfile;
  }
  // llmOperations
  // lib.optionalAttrs (decisionModel.provider != null) {
    DECISION_MODEL.key = decisionModelKey;
  };
  keysOfType =
    type: lib.filterAttrs (_: profile: profile.key != null && profile.key.type == type) keyedProfiles;
  usesCodexOAuth = keysOfType "codex-oauth" != { };
  usesCerebras = lib.any (profile: profile.baseUrl == cerebrasBaseUrl) (
    builtins.attrValues llmOperations
  );
  startupSeconds = 900;
  dbEnvironmentFile = config.sops.templates."hindsight-db.env".path;
  appEnvironmentFile = config.sops.templates."hindsight-app.env".path;
  codexAuthDir = "${cfg.dataDir}/codex";
  codexContainerDir = "/var/lib/hindsight/codex";
  codexAuthFile = "${codexAuthDir}/auth.json";
  providerSecretEnvironment = lib.mapAttrs' (
    operation: profile: lib.nameValuePair "HINDSIGHT_API_${operation}_API_KEY" profile.key.secret
  ) (keysOfType "sops");
  requiredProviderSecrets = lib.unique (builtins.attrValues providerSecretEnvironment);
  providerEnvironment =
    lib.concatLists (
      lib.mapAttrsToList (
        operation: profile:
        [
          "HINDSIGHT_API_${operation}_PROVIDER=${profile.provider}"
          "HINDSIGHT_API_${operation}_MODEL=${profile.model}"
        ]
        ++ lib.optional (builtins.isString profile.baseUrl) "HINDSIGHT_API_${operation}_BASE_URL=${profile.baseUrl}"
        ++ lib.optional (
          operation != "LLM" && profile.maxConcurrent != null
        ) "HINDSIGHT_API_${operation}_MAX_CONCURRENT=${toString profile.maxConcurrent}"
      ) llmOperations
    )
    ++ lib.mapAttrsToList (
      operation: profile: "HINDSIGHT_API_${operation}_API_KEY=${profile.key.value}"
    ) (keysOfType "plain")
    ++ lib.optional usesCerebras "HINDSIGHT_API_LLM_MAX_CONCURRENT=4";
  providerSecrets = lib.genAttrs requiredProviderSecrets (_: { });
  onepasswordSettings = lib.concatMapAttrs (
    operation: profile:
    lib.optionalAttrs (isOnepassword profile.key) {
      "HINDSIGHT_API_${operation}_API_KEY" = profile.key.reference;
    }
    // lib.optionalAttrs (isOnepassword (profile.baseUrl or null)) {
      "HINDSIGHT_API_${operation}_BASE_URL" = profile.baseUrl.reference;
    }
  );
  serverOnepasswordSettings = onepasswordSettings keyedProfiles;
  runtimeOnepasswordSettings =
    serverOnepasswordSettings
    // lib.optionalAttrs (cfg.embeddings.stagedProfile != null) (onepasswordSettings {
      EMBEDDINGS_OPENAI = stagedEmbeddingsProfile;
    });
  serverUsesRuntimeEnvironment = serverOnepasswordSettings != { };
  runtimeEnvironmentFile = "/run/hindsight-env/hindsight.env";
  codexAuthCheck = pkgs.writeShellScript "hindsight-check-codex-auth" ''
    if ! ${pkgs.podman}/bin/podman unshare ${pkgs.coreutils}/bin/test -r ${lib.escapeShellArg codexAuthFile}; then
      echo "Hindsight Codex OAuth credentials are missing: ${codexAuthFile}" >&2
      echo "Copy a dedicated Codex auth.json to that path with mode 0600." >&2
      exit 1
    fi

    if ! ${pkgs.podman}/bin/podman unshare ${pkgs.jq}/bin/jq -e '
      .auth_mode == "chatgpt"
      and (.tokens.access_token | type == "string")
      and (.tokens.account_id | type == "string")
    ' ${lib.escapeShellArg codexAuthFile} >/dev/null; then
      echo "Hindsight Codex OAuth credentials have an incompatible schema: ${codexAuthFile}" >&2
      echo 'Expected auth_mode="chatgpt" with access_token and account_id token fields.' >&2
      exit 1
    fi
  '';
  postgresInit = pkgs.writeText "hindsight-postgres-init.sql" ''
    CREATE EXTENSION IF NOT EXISTS vector;
  '';
  jsonFormat = pkgs.formats.json { };
  bankProvisioner = pkgs.callPackage ./hindsight-banks.nix { };
  banksJson = jsonFormat.generate "hindsight-banks.json" cfg.banks;
in
{
  options.modules.services.hindsight = {
    enable = lib.mkEnableOption "Hindsight agent memory";

    domain = lib.mkOption {
      type = lib.types.str;
      example = "hindsight.example.com";
      description = "Internal domain used to expose Hindsight.";
    };

    acmeHost = lib.mkOption {
      type = lib.types.str;
      example = "example.com";
      description = "Existing ACME certificate host used by the internal ingress.";
    };

    dataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/hindsight";
      description = "Persistent home and rootless Podman storage for Hindsight.";
    };

    user = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "hindsight";
        description = "User that owns and runs the rootless Hindsight Quadlets.";
      };

      uid = lib.mkOption {
        type = lib.types.int;
        default = 3020;
        description = "UID of the rootless Hindsight service user.";
      };
    };

    group = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "hindsight";
        description = "Primary group of the Hindsight service user.";
      };

      gid = lib.mkOption {
        type = lib.types.int;
        default = 3020;
        description = "GID of the Hindsight service group.";
      };
    };

    image = lib.mkOption {
      type = lib.types.str;
      # renovate: docker-image
      default = "ghcr.io/vectorize-io/hindsight:1.3.0@sha256:469ca4b49bf3863ec383cc0c509483bb58180def7c6ae0e6a592dc27369c9ff5";
      description = "Hindsight standalone container image.";
    };

    postgresImage = lib.mkOption {
      type = lib.types.str;
      # renovate: docker-image
      default = "docker.io/pgvector/pgvector:0.8.7-pg18@sha256:2358fcba361ed2233a5ed81b5fe4ca779ccb304120ce531a3bf51c0ed7e2bc11";
      description = "PostgreSQL container image with pgvector installed.";
    };

    llm = {
      retain.profile = lib.mkOption {
        type = lib.types.enum (builtins.attrNames llmProfiles);
        default = "openai-gpt-5-mini";
        description = ''
          Fixed provider and model profile for retain operations. This profile
          also supplies the global LLM fallback and, when no dedicated profile
          is selected, the consolidation defaults.
        '';
      };

      consolidation.profile = lib.mkOption {
        type = lib.types.nullOr (lib.types.enum (builtins.attrNames llmProfiles));
        default = null;
        description = ''
          Optional fixed provider and model profile for consolidation operations.
          When unset, consolidation inherits the retain profile for backward compatibility.
        '';
      };

      reflect.profile = lib.mkOption {
        type = lib.types.enum (builtins.attrNames llmProfiles);
        default = "openai-gpt-5-mini";
        description = "Fixed provider and model profile for reflect operations.";
      };

      pageRefresh.profile = lib.mkOption {
        type = lib.types.nullOr (lib.types.enum (builtins.attrNames llmProfiles));
        default = null;
        description = ''
          Optional fixed provider and model profile for mental-model (page)
          refreshes. When unset, Hindsight refreshes pages with the reflect
          settings.
        '';
      };
    };

    cliproxy.url = lib.mkOption {
      type = lib.types.str;
      default = "https://moot-llm.${config.repo.secrets.global.domain.tailnet}/v1";
      defaultText = lib.literalExpression ''"https://moot-llm.''${config.repo.secrets.global.domain.tailnet}/v1"'';
      description = ''
        OpenAI-compatible base URL of CLIProxyAPI, used by the cliproxy-* LLM
        profiles. They send the non-secret key "tailnet", so CLIProxyAPI
        attributes their calls to this host's tailnet node.
      '';
    };

    decisionModel = {
      provider = lib.mkOption {
        type = lib.types.nullOr (
          lib.types.enum [
            "hindsight"
            "typesafe"
            "cloudflare"
            "openai"
          ]
        );
        default = null;
        description = ''
          Decision model provider. Consolidation, reflect and page refreshes
          use the decision model; with the hindsight provider, recall keeps
          its reranker. Null leaves the decision model off.
        '';
      };

      baseUrl = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        example = "http://192.0.2.10:4085";
        description = ''
          Endpoint base URL, without /v1. The hindsight and typesafe providers
          POST to <baseUrl>/v1/systemone. Null takes the provider's hosted
          endpoint.
        '';
      };

      model = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        example = "hs-decide-1-flash";
        description = "Model name sent to the endpoint. Null takes the provider's default.";
      };

      maxRequestTokens = lib.mkOption {
        type = lib.types.nullOr lib.types.ints.positive;
        default = null;
        example = 26000;
        description = ''
          Most tokens one request body may carry, counted in the tokenizer
          vocabulary. Set it below the serving model's context window. Null
          takes Hindsight's default: no limit on the hindsight provider's
          hosted endpoint, 54000 for the hindsight provider on any other URL,
          26000 otherwise. Hindsight rejects values below 1000.
        '';
      };

      tokenizer = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        example = "hs-decide-1-flash";
        description = ''
          Vocabulary that maxRequestTokens is counted in. Null counts with
          Hindsight's default encoding (o200k_base), which only approximates
          the model's own.
        '';
      };

      apiKey = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = ''
          Non-secret bearer key, rendered into the unit environment. Hindsight
          refuses to start with a decision provider and no key, including on a
          self-hosted endpoint.
        '';
      };

      apiKeySecret = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        example = "hindsight/decision-model-api-key";
        description = "SOPS secret holding the bearer key, for an endpoint whose key is secret.";
      };
    };

    embeddings.profile = lib.mkOption {
      type = lib.types.enum (builtins.attrNames embeddingsProfiles);
      default = "openai-small";
      description = ''
        Fixed provider and model profile for Hindsight embeddings. Changing this
        after storing memories requires re-embedding or recreating vector data.
      '';
    };

    embeddings.stagedProfile = lib.mkOption {
      type = lib.types.nullOr (lib.types.enum (builtins.attrNames embeddingsProfiles));
      default = null;
      description = ''
        Embedding profile whose 1Password credentials are written to the
        runtime environment file while the server keeps embedding with the
        active profile, so a provider probe and `hindsight-admin reembed` can
        use it. Remove it when the profile becomes active.
      '';
    };

    extraEnvironment = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      example = {
        HINDSIGHT_API_WORKER_MAX_SLOTS = "4";
      };
      description = ''
        Extra non-secret environment variables for the Hindsight container.
        Keep credentials in the SOPS-backed environment file instead.
      '';
    };

    banks = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule {
          options.config = lib.mkOption {
            inherit (jsonFormat) type;
            description = ''
              Bank configuration overrides, keyed by bank-config API field name.
              Applied with PATCH /v1/default/banks/<id>/config, which creates a
              missing bank.
            '';
          };
          options.mentalModels = lib.mkOption {
            type = lib.types.listOf jsonFormat.type;
            default = [ ];
            description = ''
              Mental model definitions (id, name, source_query and max_tokens).
              Creation queues an initial refresh with the bank's page schedule.
              Updates by id preserve generated content.
            '';
          };
          options.directives = lib.mkOption {
            type = lib.types.listOf jsonFormat.type;
            default = [ ];
            description = ''
              Reflect directives (name, content, priority and is_active).
              Matched by name, including inactive directives.
            '';
          };
        }
      );
      default = { };
      description = ''
        Memory banks provisioned by hindsight-banks.service. On each run, the
        service also applies each bank's declared page refresh schedule
        (refresh_after_consolidation and refresh_cron) to its existing mental
        models, without changing independent full refresh schedules.
      '';
    };

    ports = {
      api = lib.mkOption {
        type = lib.types.port;
        default = 8888;
        description = "Loopback port for the Hindsight API.";
      };

      controlPlane = lib.mkOption {
        type = lib.types.port;
        default = 9999;
        description = "Loopback port for the Hindsight control plane.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.ports.api != cfg.ports.controlPlane;
        message = "Hindsight API and control-plane ports must be different.";
      }
      {
        assertion =
          decisionModel.provider == null
          || (decisionModel.apiKey == null) != (decisionModel.apiKeySecret == null);
        message = "modules.services.hindsight.decisionModel needs exactly one of apiKey and apiKeySecret.";
      }
      {
        assertion =
          cfg.embeddings.stagedProfile == null
          || (
            embeddingsProfile.key == null
            && embeddingsProfile.baseUrl == null
            && isOnepassword stagedEmbeddingsProfile.key
          );
        message = "modules.services.hindsight.embeddings.stagedProfile needs a 1Password-keyed profile and an active profile with no key and no base URL.";
      }
      {
        assertion =
          runtimeOnepasswordSettings == { } || config.modules.services.onepassword-systemd-credentials.enable;
        message = "Hindsight profiles with op:// references require the 1Password systemd credential provider.";
      }
    ];

    users.users.${cfg.user.name} = {
      inherit (cfg.user) name;
      uid = lib.mkForce cfg.user.uid;
      isNormalUser = true;
      group = cfg.group.name;
      home = cfg.dataDir;
      createHome = false;
      shell = pkgs.shadow;
      linger = true;
      autoSubUidGidRange = true;
    };

    users.groups.${cfg.group.name} = {
      inherit (cfg.group) name;
      gid = lib.mkForce cfg.group.gid;
    };

    modules.zfs.datasets.properties = {
      "rpool/encrypted/safe/svc/hindsight"."mountpoint" = cfg.dataDir;
      "rpool/encrypted/safe/svc/hindsight"."com.sun:auto-snapshot" = "false";
    };

    systemd.tmpfiles.rules = [
      "d '${cfg.dataDir}' 0750 ${cfg.user.name} ${cfg.group.name} - -"
      "d ${codexAuthDir} 0700 :${cfg.user.name} :${cfg.group.name} -"
    ];

    sops.secrets = {
      "hindsight/postgres-password" = { };
      "hindsight/api-key" = { };
      "hindsight/control-plane-access-key" = { };
    }
    // providerSecrets;

    sops.templates = {
      "hindsight-db.env" = {
        owner = cfg.user.name;
        group = cfg.group.name;
        mode = "0400";
        content = "POSTGRES_PASSWORD=${config.sops.placeholder."hindsight/postgres-password"}\n";
      };

      "hindsight-app.env" = {
        owner = cfg.user.name;
        group = cfg.group.name;
        mode = "0400";
        content =
          lib.concatStringsSep "\n" (
            [
              "HINDSIGHT_API_DATABASE_URL=postgresql://hindsight:${
                config.sops.placeholder."hindsight/postgres-password"
              }@hindsight-db:5432/hindsight"
            ]
            ++ lib.mapAttrsToList (
              environmentVariable: secret: "${environmentVariable}=${config.sops.placeholder.${secret}}"
            ) providerSecretEnvironment
            ++ [
              "HINDSIGHT_API_TENANT_API_KEY=${config.sops.placeholder."hindsight/api-key"}"
              "HINDSIGHT_CP_DATAPLANE_API_KEY=${config.sops.placeholder."hindsight/api-key"}"
              "HINDSIGHT_CP_ACCESS_KEY=${config.sops.placeholder."hindsight/control-plane-access-key"}"
            ]
          )
          + "\n";
      };
    };

    virtualisation.quadlet = {
      enable = true;

      networks.hindsight = {
        uid = cfg.user.uid;
        autoStart = true;
        networkConfig.NetworkName = "hindsight";
      };

      volumes.hindsight-db-data = {
        uid = cfg.user.uid;
        autoStart = true;
        volumeConfig.VolumeName = "hindsight-db-data";
      };

      containers = {
        hindsight-db = {
          uid = cfg.user.uid;
          autoStart = true;
          unitConfig = {
            After = [ "network-online.target" ];
            Wants = [ "network-online.target" ];
            StartLimitIntervalSec = 0;
          };
          serviceConfig = {
            ExecStartPre = [ "${pkgs.coreutils}/bin/test -r ${dbEnvironmentFile}" ];
            Restart = "on-failure";
            RestartMode = "direct";
            RestartSec = "5s";
            TimeoutStopSec = "120s";
          };
          containerConfig = {
            Image = cfg.postgresImage;
            ContainerName = "hindsight-db";
            ShmSize = "512m";
            Network = "hindsight.network";
            EnvironmentFile = [ dbEnvironmentFile ];
            Environment = [
              "POSTGRES_USER=hindsight"
              "POSTGRES_DB=hindsight"
            ];
            Volume = [
              "hindsight-db-data.volume:/var/lib/postgresql/18/docker"
              "${postgresInit}:/docker-entrypoint-initdb.d/10-hindsight.sql:ro"
            ];
            HealthCmd = "pg_isready -U hindsight -d hindsight";
            HealthInterval = "10s";
            HealthTimeout = "5s";
            HealthRetries = 10;
            HealthStartPeriod = "30s";
            HealthOnFailure = "kill";
            Notify = "healthy";
          };
        };

        hindsight = {
          uid = cfg.user.uid;
          autoStart = true;
          unitConfig = {
            Requires = [ "hindsight-db.service" ];
            After = [
              "hindsight-db.service"
              "network-online.target"
            ];
            Wants = [ "network-online.target" ];
            StartLimitIntervalSec = 0;
          };
          serviceConfig = {
            ExecStartPre = [
              "${pkgs.coreutils}/bin/test -r ${appEnvironmentFile}"
            ]
            ++ lib.optional serverUsesRuntimeEnvironment "${pkgs.coreutils}/bin/test -r ${runtimeEnvironmentFile}"
            ++ lib.optionals usesCodexOAuth [ codexAuthCheck ];
            Restart = "on-failure";
            RestartMode = "direct";
            RestartSec = "5s";
            TimeoutStartSec = "${toString startupSeconds}s";
            TimeoutStopSec = "120s";
          };
          containerConfig = {
            Image = cfg.image;
            ContainerName = "hindsight";
            StopTimeout = 75;
            Network = "hindsight.network";
            EnvironmentFile = [
              appEnvironmentFile
            ]
            ++ lib.optional serverUsesRuntimeEnvironment runtimeEnvironmentFile;
            Environment = [
              "HINDSIGHT_API_VECTOR_EXTENSION=pgvector"
              "HINDSIGHT_API_EMBEDDINGS_PROVIDER=${embeddingsProfile.provider}"
              "${embeddingsProfile.modelEnvironment}=${embeddingsProfile.model}"
              "HINDSIGHT_API_WORKER_ID=${config.networking.hostName}"
              "HINDSIGHT_API_HOST=0.0.0.0"
              "HINDSIGHT_API_PORT=8888"
              "HINDSIGHT_CP_DATAPLANE_API_URL=http://127.0.0.1:8888"
              "HINDSIGHT_API_TENANT_EXTENSION=hindsight_api.extensions.builtin.tenant:ApiKeyTenantExtension"
              "HINDSIGHT_API_STARTUP_WAIT_SECONDS=${toString startupSeconds}"
            ]
            ++ providerEnvironment
            ++ decisionModelEnvironment
            ++ lib.optionals usesCodexOAuth [
              "CODEX_HOME=${codexContainerDir}"
            ]
            ++ lib.mapAttrsToList (name: value: "${name}=${value}") cfg.extraEnvironment;
            Volume = lib.optionals usesCodexOAuth [
              "${codexAuthDir}:${codexContainerDir}:U"
            ];
            PublishPort = [
              "127.0.0.1:${toString cfg.ports.api}:8888"
              "127.0.0.1:${toString cfg.ports.controlPlane}:9999"
            ];
            # Upstream runtime images no longer ship curl.
            HealthCmd = "python3 -c \"import urllib.request; urllib.request.urlopen('http://127.0.0.1:8888/health', timeout=5).close()\"";
            HealthInterval = "30s";
            HealthTimeout = "10s";
            HealthRetries = 5;
            HealthStartPeriod = "${toString startupSeconds}s";
            HealthOnFailure = "kill";
          };
        };
      };
    };

    modules.services.onepassword-systemd-credentials.consumers.hindsight-env-setup = lib.mkIf (
      runtimeOnepasswordSettings != { }
    ) runtimeOnepasswordSettings;

    systemd.services.hindsight-env-setup = lib.mkIf (runtimeOnepasswordSettings != { }) {
      description = "Prepare Hindsight environment from 1Password credentials";
      wantedBy = [ "multi-user.target" ];
      wants = [ "user@${toString cfg.user.uid}.service" ];
      after = [ "user@${toString cfg.user.uid}.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        RuntimeDirectory = "hindsight-env";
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
        '') (builtins.attrNames runtimeOnepasswordSettings)}
        : > ${runtimeEnvironmentFile}.tmp
        ${lib.concatMapStrings (name: ''
          printf '%s=' ${name} >> ${runtimeEnvironmentFile}.tmp
          cat "$CREDENTIALS_DIRECTORY/${name}" >> ${runtimeEnvironmentFile}.tmp
          printf '\n' >> ${runtimeEnvironmentFile}.tmp
        '') (builtins.attrNames runtimeOnepasswordSettings)}
        chown ${cfg.user.name}:${cfg.group.name} ${runtimeEnvironmentFile}.tmp
        chmod 0400 ${runtimeEnvironmentFile}.tmp
        mv -f ${runtimeEnvironmentFile}.tmp ${runtimeEnvironmentFile}
      ''
      + lib.optionalString serverUsesRuntimeEnvironment ''
        ${config.systemd.package}/bin/systemctl \
          --machine=${cfg.user.name}@.host --user restart hindsight.service
      '';
    };

    system.build = {
      hindsight-banks = bankProvisioner;
      hindsight-banks-json = banksJson;
    };

    systemd.services.hindsight-banks = lib.mkIf (cfg.banks != { }) {
      description = "Provision Hindsight memory banks";
      wantedBy = [ "multi-user.target" ];
      after = [
        "sops-install-secrets.service"
        "user@${toString cfg.user.uid}.service"
      ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        DynamicUser = true;
        LoadCredential = "api-key:${config.sops.secrets."hindsight/api-key".path}";
        ExecStartPre = "${lib.getExe pkgs.curl} --silent --show-error --fail --output /dev/null --max-time 10 --retry 180 --retry-delay 5 --retry-all-errors http://127.0.0.1:${toString cfg.ports.api}/health";
        ExecStart = "${lib.getExe bankProvisioner} http://127.0.0.1:${toString cfg.ports.api} %d/api-key ${banksJson}";
        TimeoutStartSec = "20min";
      };
    };

    site.gatus.endpoints = [
      {
        name = "Hindsight";
        group = config.site.gatus.groups.home;
        url = "https://${cfg.domain}/hindsight-api/health";
      }
    ];

    modules.services.caddy.routes.hindsight = {
      publicHost = cfg.domain;
      handlerConfig = ''
        handle_path /hindsight-api/* {
          request_body {
            max_size 100MiB
          }
          reverse_proxy 127.0.0.1:${toString cfg.ports.api}
        }
        handle {
          reverse_proxy 127.0.0.1:${toString cfg.ports.controlPlane}
        }
      '';
    };

  };
}

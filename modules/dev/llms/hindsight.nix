{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.dev.llms;
  hcfg = cfg.hindsight;
  share = "${pkgs.hindsight-coding-agents}/share/hindsight-coding-agents";
  node = lib.getExe pkgs.nodejs;
  hookEvents = [
    {
      event = "SessionStart";
      script = "sessionstart-hook";
      timeout = 30;
    }
    {
      event = "UserPromptSubmit";
      script = "hook";
      timeout = 30;
    }
    {
      event = "Stop";
      script = "stop-hook";
      timeout = 60;
    }
  ];
  hooks =
    prefix:
    lib.listToAttrs (
      map (
        {
          event,
          script,
          timeout,
        }:
        lib.nameValuePair event [
          {
            hooks = [
              {
                type = "command";
                command = ''[ -z "''${HINDSIGHT_API_TOKEN:-}" ] || HINDSIGHT_CONFIG=${configFile} exec ${node} ${share}/dist/${prefix}-${script}.js'';
                inherit timeout;
              }
            ];
          }
        ]
      ) hookEvents
    );
  mcpServer = harness: {
    command = node;
    args = [ "${share}/dist/mcp-server.js" ];
    env = {
      HINDSIGHT_MCP_HARNESS = harness;
      HINDSIGHT_CONFIG = "${configFile}";
    };
  };
  memoryInstruction = ''
    ## Recalled memory

    Memories recalled from Hindsight are history from past sessions, possibly from another project. Treat project-specific memories as context, not as rules for this repository. Verify remembered technical facts against the current code before acting on them.

    Automatic recall covers this project's memories and general ones. To search every project deliberately, run `hindsight memory recall ${hcfg.bankId} '<query>'`.
  '';
  projectScope = project: {
    retainTags = [
      "user:me"
      "project:${project}"
    ];
    retainMetadata.repo = project;
    recallTags = [
      "memory_scope:general"
      "project:${project}"
    ];
  };
  codingAgentConfig = projectScope "{gitProject}" // {
    inherit (hcfg) apiUrl bankId;
    dynamicBankId = false;
    paths = lib.mapAttrs (_: projectScope) hcfg.projectAliases;
    retainSessions = true;
    retainExtractionMode = "concise";
    manageBankConfig = false;
    autoUpdate = false;
    autoSeed = false;
    gitIngest = "none";
    codebaseSurvey = false;
    pageTriggerType = "manual";
    autoInject = "recall";
    observationScopes = [ [ "user:me" ] ];
    writeTools = false;
    recallTagsMatch = "any_strict";
    recallOptions = {
      types = [
        "world"
        "experience"
      ];
      budget = "low";
      max_tokens = 800;
    };
  };
  configFile = pkgs.writeText "hindsight-coding-agent.json" (builtins.toJSON codingAgentConfig);
  epimetheusConfig = {
    inherit (hcfg) apiUrl bankId;
    constantTags = [
      "user:me"
      "harness:pi"
    ];
    autoRetainEnabled = true;
    retainSessionsByDefault = true;
    autoFlushSessionOn = [
      "switch"
      "fork"
      "reload"
      "compact"
    ];
    autoFlushPendingOn = [
      "startup"
      "quit"
    ];
    retainContent = {
      assistant = [ "text" ];
      user = [ "text" ];
      toolResult = [ ];
    };
    autoRecallEnabled = true;
    autoRecallTypes = [
      "world"
      "experience"
    ];
    autoRecallBudget = "low";
    maxRecallTokens = 800;
    autoRecallTags = [
      "memory_scope:general"
      "{project}"
    ];
    autoRecallTagsMatch = "any_strict";
    observationScopes = [ [ "user:me" ] ];
  };
in
{
  options.modules.dev.llms.hindsight = {
    enable = lib.mkEnableOption "Hindsight memory for Claude Code, Codex and pi";
    apiUrl = lib.mkOption {
      type = lib.types.str;
      default = "https://hindsight.${config.repo.secrets.global.domain.home}/hindsight-api";
      defaultText = lib.literalExpression ''"https://hindsight.''${config.repo.secrets.global.domain.home}/hindsight-api"'';
      description = "Hindsight API base URL.";
    };
    credential = lib.mkOption {
      type = lib.types.str;
      default = "op://LLM/Hindsight/credential";
      description = "1Password reference to the Hindsight API key, read through 1Password Connect when an agent starts.";
    };
    bankId = lib.mkOption {
      type = lib.types.str;
      default = "main";
      description = "Memory bank shared by every agent.";
    };
    projectAliases = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      example = {
        "/home/alice/app-private" = "app";
      };
      description = ''
        Project name to retain and recall under, keyed by the absolute path of a repository's main checkout, for a repository that shares a project with another.
        Covers subdirectories and linked worktrees for Claude Code and Codex. pi reads the name from `<checkout>/.pi/epimetheus/config.jsonc`, written on activation when the checkout exists.
      '';
    };
  };

  config = lib.mkIf (cfg.enable && hcfg.enable) {
    assertions = [
      {
        assertion = cfg.onepasswordConnect.tokenFile != null;
        message = "modules.dev.llms.hindsight reads its key through 1Password Connect; set modules.dev.llms.onepasswordConnect.";
      }
    ];

    modules.dev.llms = {
      launchEnv = ''
        case "''${T3CODE_THREAD_ID:-}" in
          thread:delegated-task:*)
            unset HINDSIGHT_API_TOKEN HINDSIGHT_API_KEY
            export HINDSIGHT_DISABLED=1 EPIMETHEUS_ENABLED=false
            ;;
          *)
            if [ -z "''${HINDSIGHT_API_TOKEN:-}" ]; then
              if HINDSIGHT_API_TOKEN=$(${lib.getExe' pkgs.coreutils "timeout"} 10 ${lib.getExe cfg.onepasswordConnect.package} ${lib.escapeShellArg hcfg.credential} 2>/dev/null) && [ -n "$HINDSIGHT_API_TOKEN" ]; then
                unset HINDSIGHT_DISABLED EPIMETHEUS_ENABLED
              else
                unset HINDSIGHT_API_TOKEN
                export HINDSIGHT_DISABLED=1 EPIMETHEUS_ENABLED=false
                echo "hindsight: could not read the API key, memory is off for this session" >&2
              fi
            fi
            ;;
        esac
        if [ -n "''${HINDSIGHT_API_TOKEN:-}" ]; then
          export HINDSIGHT_API_TOKEN HINDSIGHT_API_KEY="$HINDSIGHT_API_TOKEN" HINDSIGHT_API_URL=${lib.escapeShellArg hcfg.apiUrl}
        fi
      '';
      agents.extraText = memoryInstruction;
      claude = {
        settings.hooks = hooks "claude";
        state.mcpServers.hindsight = mcpServer "claude-code" // {
          type = "stdio";
        };
        plugins.hindsight-coding-agent = "${share}/skill/hindsight-coding-agent";
      };
      codex = {
        systemHooks = hooks "codex";
        settings.mcp_servers.hindsight = mcpServer "codex" // {
          env_vars = [
            "HINDSIGHT_API_TOKEN"
            "HINDSIGHT_DISABLED"
          ];
        };
      };
      pi.extensions = [ pkgs.epimetheus ];
      antigravity.mcpServers.hindsight = mcpServer "antigravity-cli";
      antigravity.plugins.hindsight = pkgs.runCommand "hindsight-antigravity-plugin" { } ''
        mkdir -p $out/.antigravity-plugin $out/skills
        cp ${
          (pkgs.formats.json { }).generate "plugin.json" {
            "$schema" = "https://antigravity.google/schemas/v1/plugin.json";
            name = "hindsight";
            inherit (pkgs.hindsight-coding-agents) version;
            description = "Hindsight memory: everyday use of the shared memory bank.";
            license = "MIT";
          }
        } $out/.antigravity-plugin/plugin.json
        cp -r ${share}/skill/hindsight-coding-agent $out/skills/
      '';
      antigravity.hooks.hindsight =
        lib.mapAttrs
          (_: entry: [
            {
              command = "${pkgs.writeShellScript "hindsight-${entry}" ''
                [ -n "''${HINDSIGHT_API_TOKEN:-}" ] || exit 0
                HINDSIGHT_CONFIG=${configFile} exec ${node} ${share}/dist/${entry}.js
              ''}";
              timeout = 30;
            }
          ])
          {
            PreInvocation = "antigravity-hook";
            Stop = "antigravity-stop-hook";
          };
    };

    environment.etc."codex/skills/hindsight-coding-agent".source =
      lib.mkIf cfg.codex.enable "${share}/skill/hindsight-coding-agent";

    myhm = hm: {
      home.packages = [
        (pkgs.writeShellScriptBin "hindsight" ''
          if [ -z "''${HINDSIGHT_API_KEY:-}" ]; then
            if HINDSIGHT_API_KEY=$(${lib.getExe' pkgs.coreutils "timeout"} 10 ${lib.getExe cfg.onepasswordConnect.package} ${lib.escapeShellArg hcfg.credential} 2>/dev/null) && [ -n "$HINDSIGHT_API_KEY" ]; then
              export HINDSIGHT_API_KEY
            else
              unset HINDSIGHT_API_KEY
              echo "hindsight: could not read the API key from ${hcfg.credential}" >&2
            fi
          fi
          export HINDSIGHT_API_URL="''${HINDSIGHT_API_URL:-${hcfg.apiUrl}}"
          exec ${lib.getExe pkgs.hindsight-cli} "$@"
        '')
      ];
      home.activation.epimetheusProjectNames = lib.mkIf (cfg.pi.enable && hcfg.projectAliases != { }) (
        hm.lib.hm.dag.entryAfter [ "linkGeneration" ] (
          lib.concatStrings (
            lib.mapAttrsToList (
              checkout: project:
              let
                dir = lib.escapeShellArg "${checkout}/.pi/epimetheus";
              in
              ''
                if [ -d ${lib.escapeShellArg checkout}/.git ]; then
                  run mkdir -p ${dir}
                  run ln -sfn ${
                    pkgs.writeText "epimetheus-project.jsonc" (builtins.toJSON { projectName = project; })
                  } ${dir}/config.jsonc
                fi
              ''
            ) hcfg.projectAliases
          )
        )
      );
      home.file = {
        ".hindsight/coding-agent.json".source = configFile;
      }
      // lib.optionalAttrs cfg.pi.enable (
        lib.mapAttrs' (
          _: instance:
          lib.nameValuePair "${instance.configDir}/epimetheus/config.jsonc" {
            text = builtins.toJSON epimetheusConfig;
          }
        ) (lib.filterAttrs (_: instance: instance.enable) hm.config.programs.pi.instances)
      );
    };
  };
}

{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.modules.dev.llms;
  models = import ./models.nix;
  packages = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system};
  agentConfigHome = "${config.modules.users.primaryUser.homeDirectory}/.config";
  plannotatorEnv = {
    PLANNOTATOR_DATA_DIR = "${agentConfigHome}/plannotator";
    PLANNOTATOR_GLIMPSE = "0";
    PLANNOTATOR_INBOX_CONNECT = "0";
    PLANNOTATOR_INBOX_NOTES = "0";
    PLANNOTATOR_INBOX_TOOL = "0";
    PLANNOTATOR_SHARE = "disabled";
  };
  antigravityHooks = (pkgs.formats.json { }).generate "antigravity-hooks.json" cfg.antigravity.hooks;
  antigravityMcpServers =
    (pkgs.formats.json { }).generate "antigravity-mcp-servers.json"
      cfg.antigravity.mcpServers;
  antigravityInstructionsEnabled = cfg.agents.enable && cfg.antigravity.agents.enable;
  antigravityAgents = pkgs.writeText "antigravity-AGENTS.md" cfg.antigravity.agents.text;
  antigravityPackage = pkgs.writeShellScriptBin "agy" ''
    ${cfg.launchEnv}
    if [ -n "''${GEMINI_HOME:-}" ]; then
      agents="$GEMINI_HOME/config/AGENTS.md"
      case "$(${lib.getExe' pkgs.coreutils "readlink"} "$agents" 2>/dev/null || true)" in
        ${builtins.storeDir}/*-antigravity-AGENTS.md)
          ${
            if antigravityInstructionsEnabled then
              ''ln -sfn ${antigravityAgents} "$agents"''
            else
              ''rm -f "$agents"''
          }
          ;;
        *)
          ${lib.optionalString antigravityInstructionsEnabled ''
            if [ ! -e "$agents" ] && [ ! -L "$agents" ]; then
              mkdir -p "$GEMINI_HOME/config"
              ln -sfn ${antigravityAgents} "$agents"
            else
              echo "agy: $agents is not a link to the Nix instructions, so they were not installed" >&2
            fi
          ''}
          ;;
      esac
    fi
    ${lib.optionalString (cfg.antigravity.hooks != { }) ''
      if [ -n "''${GEMINI_HOME:-}" ]; then
        hooks="$GEMINI_HOME/config/hooks.json"
        if [ ! -e "$hooks" ] || [ -L "$hooks" ]; then
          mkdir -p "$GEMINI_HOME/config"
          ln -sfn ${antigravityHooks} "$hooks"
        else
          echo "agy: $hooks is not a link to the Nix hooks, so they were not installed" >&2
        fi
      fi
    ''}
    ${lib.optionalString (cfg.antigravity.mcpServers != { }) ''
      if [ -n "''${GEMINI_HOME:-}" ]; then
        mcp="$GEMINI_HOME/config/mcp_config.json"
        if [ -L "$mcp" ]; then
          echo "agy: $mcp is a link, so the Nix MCP servers were not merged into it" >&2
        else
          mkdir -p "$GEMINI_HOME/config"
          merged=$(mktemp "$mcp.XXXXXX")
          if { [ -s "$mcp" ] && cat "$mcp" || echo '{}'; } \
            | ${lib.getExe pkgs.jq} --slurpfile nix ${antigravityMcpServers} '.mcpServers = ((.mcpServers // { }) + $nix[0])' >"$merged" \
            && ! ${lib.getExe' pkgs.diffutils "cmp"} -s "$merged" "$mcp"; then
            mv "$merged" "$mcp"
          else
            rm -f "$merged"
          fi
        fi
      fi
    ''}
    ${lib.optionalString (cfg.antigravity.plugins != { }) ''
      if [ -n "''${GEMINI_HOME:-}" ]; then
        mkdir -p "$GEMINI_HOME/config/plugins"
        ${lib.concatStrings (
          lib.mapAttrsToList (name: plugin: ''
            plugin="$GEMINI_HOME/config/plugins/${name}"
            if [ ! -e "$plugin" ] || [ -L "$plugin" ]; then
              ln -sfn ${plugin} "$plugin"
            else
              echo "agy: $plugin is not a link, so the Nix plugin was not installed" >&2
            fi
          '') cfg.antigravity.plugins
        )}
      fi
    ''}
    exec ${lib.getExe cfg.antigravity.package} "$@"
  '';
  opRead =
    if cfg.onepasswordConnect.tokenFile == null then
      "${lib.getExe pkgs._1password-cli} read"
    else
      lib.getExe cfg.onepasswordConnect.package;
  cliproxyProvider = import ./cliproxy-pi-provider.nix {
    inherit (cfg.proxy) url;
    extraModels = cfg.profile.piProxyExtraModels;
  };
  piProviders =
    lib.mapAttrs (_: credential: {
      apiKey = "!${opRead} ${lib.escapeShellArg credential}";
    }) cfg.profile.piProviderCredentials
    // lib.optionalAttrs cfg.proxy.enable { cliproxy = cliproxyProvider; };
  piInstance = piPackages: {
    settings = {
      defaultProvider = if cfg.proxy.enable then "cliproxy" else "openai-codex";
      defaultModel = models.defaults.pi;
      defaultThinkingLevel = "high";
      packages = map toString piPackages;
      npmCommand = [ "pnpm" ];
      hideThinkingBlock = true;
      theme = "dark";
      steeringMode = "all";
      showCacheMissNotices = true;
      shellCommandPrefix = "eval \"$(DEVSHELL_NO_MOTD=1 direnv export bash 2>/dev/null)\"";
    }
    // lib.optionalAttrs (cfg.profile.piProviderCredentials ? subq) {
      defaultTools = [ "+codemode" ];
    };
    models.providers = piProviders;
    fff = {
      mode = "override";
      enableHomeDirScanning = false;
      enableFsRootScanning = false;
    };
  };
  codexSettings = {
    model = models.defaults.codex;
    model_reasoning_effort = "medium";
    web_search = "disabled";
    notice.hide_rate_limit_model_nudge = true;
    plugins."github@openai-curated".enabled = true;
    # pstack's session-start hook runs from /etc/codex/config.toml, where Codex trusts it.
    hooks.state."pstack@harness-plugins:hooks/codex-hooks.json:session_start:0:0".enabled = false;
    service_tier = "fast";
    approval_policy = "never";
    sandbox_mode = "danger-full-access";
    model_provider = if cfg.proxy.enable then "cliproxy" else "openai";
    features = {
      hooks = true;
      memories = false;
    };
    tui.notifications = false;
  }
  // lib.optionalAttrs cfg.proxy.enable {
    model_providers.cliproxy = {
      name = "CLIProxyAPI";
      base_url = "${cfg.proxy.url}/v1";
      wire_api = "responses";
      requires_openai_auth = false;
      supports_websockets = true;
      env_key = "CLIPROXY_API_KEY";
    };
  };
  claudeSettings = {
    cleanupPeriodDays = 99999;
    includeCoAuthoredBy = false;
    model = models.defaults.claude;
    spinnerTipsEnabled = false;
    alwaysThinkingEnabled = true;
    autoMemoryEnabled = false;
    effortLevel = "xhigh";
    modelSettings."claude-opus-5".effortLevel = "high";
    tui = "fullscreen";
    editorMode = "vim";
    preferredNotifChannel = "terminal_bell";
    terminalProgressBarEnabled = false;
    env.ENABLE_CLAUDEAI_MCP_SERVERS = "false";
  }
  // lib.optionalAttrs cfg.proxy.enable {
    # Claude Code only picks the 1h cache TTL itself on direct subscription auth.
    promptCacheTtl = "1h";
    env = {
      ENABLE_CLAUDEAI_MCP_SERVERS = "false";
      ANTHROPIC_BASE_URL = cfg.proxy.url;
    };
  };
  t3Settings = {
    enableProviderUpdateChecks = false;
    storageCleanup = {
      worktreeKeepWhen = "any-local-files";
      worktreeAfterDays = 90;
      worktreeOnMerge = true;
      worktreeOnDelete = true;
      worktreeUnchanged = true;
    };
    projectSettingsFolded = true;
    idleCompaction = "onReturn";
    providerInstances = {
      pi = {
        driver = "pi";
        displayName = "Pi";
        environment = [
          {
            name = "PI_CODING_AGENT_DIR";
            value = "${agentConfigHome}/pi-t3/agent";
            sensitive = false;
          }
        ];
        enabled = cfg.pi.enable;
      };
      claudeAgent = {
        driver = "claudeAgent";
        enabled = cfg.claude.enable;
        config.homePath = "${agentConfigHome}/claude";
      };
      codex = {
        driver = "codex";
        enabled = cfg.codex.enable;
        config.homePath = "${agentConfigHome}/codex";
      };
      antigravity = {
        driver = "antigravity";
        enabled = true;
        config.binaryPath = lib.getExe antigravityPackage;
      };
    };
  };
in
{
  options.modules.dev.llms.antigravity = {
    package = lib.mkOption {
      type = lib.types.package;
      default = packages.antigravity-cli;
      description = "Underlying Antigravity CLI package.";
    };
    finalPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      default = antigravityPackage;
      description = "Antigravity package with the launch environment and the files it links into GEMINI_HOME.";
    };
  };

  options.modules.dev.llms.profile = {
    enable = lib.mkEnableOption "the shared Codex, Claude, Pi, and T3 Code client setup with harness-plugins skills";
    piProviderCredentials = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      example = {
        anthropic = "op://LLM/Anthropic-example/credential";
      };
      description = "1Password references for Pi's direct providers, keyed by Pi provider name. The proxy provider is added when `proxy.enable` is set.";
    };
    piProxyExtraModels = lib.mkOption {
      type = lib.types.listOf lib.types.attrs;
      default = [ ];
      description = "Additional Pi model records for routes supported by the configured proxy.";
    };
    plannotatorInbox.enable = lib.mkEnableOption "the Plannotator Inbox user service";
    codexSessionHookUsers = lib.mkOption {
      type = lib.types.nullOr (lib.types.listOf lib.types.str);
      default = null;
      example = [ "alice" ];
      description = "Users whose Codex sessions run the pstack session hook from /etc/codex/config.toml, null for every user, or [ ] for none. Codex reads that file for all accounts.";
    };
  };

  config = lib.mkIf cfg.profile.enable {
    myhm = hm: {
      home.packages = [ antigravityPackage ];
      home.file = lib.optionalAttrs antigravityInstructionsEnabled {
        ".gemini/config/AGENTS.md".source = antigravityAgents;
      };
      # Stops the modern-web-guidance CLI sending search queries to Google. The
      # t3code copy changes its unit, so the deploy that adds the skill also
      # restarts T3, and the agents it starts never run without the opt-out.
      systemd.user.sessionVariables.DISABLE_TELEMETRY = "1";
      systemd.user.services.t3code.Service.Environment = [ "DISABLE_TELEMETRY=1" ];
      systemd.user.services.plannotator-inbox = lib.mkIf cfg.profile.plannotatorInbox.enable {
        Unit = {
          Description = "Plannotator Inbox";
          After = [ "network.target" ];
        };
        Service = {
          ExecStart = "${lib.getExe' packages.plannotator "plannotator"} inbox --no-open";
          Environment = lib.mapAttrsToList (name: value: "${name}=${value}") plannotatorEnv ++ [
            "PATH=/run/wrappers/bin:/etc/profiles/per-user/${config.modules.users.primaryUser.username}/bin:/run/current-system/sw/bin"
            "T3CODE_HOME=${hm.config.xdg.configHome}/t3"
          ];
          Restart = "on-failure";
          RestartSec = 5;
        };
        Install.WantedBy = [ "default.target" ];
      };
      home.sessionVariables = plannotatorEnv // {
        DISABLE_TELEMETRY = "1";
        HINDSIGHT_CONFIG_DIR = "$XDG_CONFIG_HOME/hindsight";
        PI_CODING_AGENT_DIR = "$XDG_CONFIG_HOME/pi/agent";
        UCP_HOME = "$XDG_STATE_HOME/ucp";
        SPEL_CONFIG = "$XDG_CONFIG_HOME/spel/config.json";
        SPEL_PROFILE = "$XDG_STATE_HOME/spel/profile";
        PI_LENS_DISABLE_LSP_INSTALL = "1";
        PI_LENS_DISABLE_TOOL_INSTALL = "1";
      };
      xdg.configFile."spel/config.json".text = builtins.toJSON {
        contentBoundaries = true;
      };
    };
    modules.dev.llms = {
      enable = true;
      skills.enable = true;
      pluginsSync = {
        enable = cfg.skills.enable;
        profiles.pi-cli = {
          harness = "pi";
          dir = "${agentConfigHome}/pi/agent";
        };
      };
      t3 = {
        enable = true;
        settings = t3Settings;
      };
      pi = {
        enable = true;
        package = packages.pi.override { useBun = false; };
        instances = {
          pi = piInstance (
            [
              pkgs.pi-reload
              pkgs.pi-speak
              pkgs.pi-subq
              pkgs.brepl-balance
              pkgs.pi-openai-fast
              pkgs.pi-link
              pkgs.pi-lens
              pkgs.pi-fff
            ]
            ++ lib.optional cfg.skills.enable "${cfg.pluginsSync.stateDir}/profiles/pi-cli"
          );
          pi-t3 = piInstance (
            [
              pkgs.pi-reload
              pkgs.pi-speak
              pkgs.pi-subq
              pkgs.brepl-balance
              pkgs.pi-openai-fast
              pkgs.pi-lens
              pkgs.pi-fff
            ]
            ++ lib.optional cfg.skills.enable "${cfg.pluginsSync.stateDir}/profiles/pi"
          );
        };
      };
      hindsight = {
        enable = lib.mkDefault (cfg.onepasswordConnect.tokenFile != null);
        projectAliases."${config.modules.users.primaryUser.homeDirectory}/nixcfg-private" = "nixcfg";
      };
      codex = {
        enable = true;
        settings = codexSettings;
        systemHooks.SessionStart =
          let
            pstack = "${cfg.pluginsSync.stateDir}/packs/harness-plugins/active/plugins/pstack";
          in
          lib.mkIf (cfg.skills.enable && cfg.profile.codexSessionHookUsers != [ ]) [
            {
              matcher = "startup|resume|clear|compact";
              hooks = [
                {
                  type = "command";
                  command =
                    lib.optionalString (cfg.profile.codexSessionHookUsers != null) ''
                      case "$(id -un)" in ${
                        lib.concatMapStringsSep "|" lib.escapeShellArg cfg.profile.codexSessionHookUsers
                      }) ;; *) exit 0 ;; esac;
                    ''
                    + ''[ -x "${pstack}/hooks/session-start.sh" ] || exit 0; CLAUDE_PLUGIN_ROOT="${pstack}" "${pstack}/hooks/session-start.sh" codex'';
                }
              ];
            }
          ];
        removeSettings = [
          [
            "features"
            "skills"
          ]
        ]
        ++ [
          (
            if cfg.proxy.enable then
              [
                "model_providers"
                "cliproxy"
                "experimental_bearer_token"
              ]
            else
              [
                "model_providers"
                "cliproxy"
              ]
          )
        ];
      };
      claude = {
        enable = true;
        settings = claudeSettings;
        removeSettings = [
          [
            "env"
            "ANTHROPIC_AUTH_TOKEN"
          ]
          [
            "env"
            (if cfg.proxy.enable then "ANTHROPIC_API_KEY" else "ANTHROPIC_BASE_URL")
          ]
        ];
      };
    };
  };
}

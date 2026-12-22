{
  config,
  lib,
  pkgs,
  ...
}:

let
  llms = config.modules.dev.llms;
  cfg = llms.t3;
  inherit (config.modules.users.primaryUser) username uid homeDirectory;
  package = pkgs.t3code.override {
    providerPackages =
      lib.optional llms.codex.enable llms.codex.finalPackage
      ++ lib.optional llms.claude.enable llms.claude.finalPackage
      ++ lib.optional llms.pi.enable llms.pi.finalPackage;
  };
  jsonFormat = pkgs.formats.json { };
  json5 = pkgs.python3Packages.toPythonApplication pkgs.python3Packages.json5;
in
{
  options.modules.dev.llms.t3 = {
    enable = lib.mkEnableOption "the T3 Code headless user service";
    settings = lib.mkOption {
      inherit (jsonFormat) type;
      default = { };
      description = "T3 settings, merged deeply across modules and into the user's settings file.";
    };
    desktop.enable = lib.mkEnableOption "the T3 Code desktop app";
    desktop.port = lib.mkOption {
      type = lib.types.nullOr lib.types.port;
      default = null;
      description = "Fixed loopback port for the Desktop backend, or null to scan for a free port.";
    };
    desktop.manageSettings = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Merge `settings` into the desktop app's settings file and give user services the agent config directories.";
    };
    port = lib.mkOption {
      type = lib.types.nullOr lib.types.port;
      default = null;
      description = "HTTP/WebSocket port for `t3 serve`, or null for T3's default.";
    };
    tailscaleServePort = lib.mkOption {
      type = lib.types.nullOr lib.types.port;
      default = null;
      description = "Tailscale Serve HTTPS port, or null to disable. Grants the primary user Tailscale operator access.";
    };
    startAtBoot = lib.mkEnableOption "the headless server at boot, without a login";
  };

  config = lib.mkIf (cfg.enable || cfg.desktop.enable) {
    modules.dev.llms.t3.settings = {
      enableProviderUpdateChecks = false;
      providerInstances = {
        claudeAgent = {
          driver = "claudeAgent";
          enabled = llms.claude.enable;
          config.homePath = "${homeDirectory}/.config/claude";
        };
        codex = {
          driver = "codex";
          enabled = llms.codex.enable;
          config.homePath = "${homeDirectory}/.config/codex";
        };
        pi = {
          driver = "pi";
          enabled = llms.pi.enable;
        };
        antigravity = {
          driver = "antigravity";
          enabled = lib.mkDefault false;
        };
      };
    };

    services.tailscale.extraSetFlags = lib.mkIf (cfg.tailscaleServePort != null) [
      "--operator=${username}"
    ];
    users.users.${username}.linger = lib.mkIf cfg.startAtBoot true;
    systemd.services."user@${toString uid}" = lib.mkIf cfg.enable (
      let
        tailscaleUnits = lib.optionals (cfg.startAtBoot && cfg.tailscaleServePort != null) [
          "tailscaled.service"
          "tailscaled-set.service"
        ];
      in
      {
        overrideStrategy = "asDropin";
        restartIfChanged = false;
        enableDefaultPath = false;
        wants = tailscaleUnits;
        after = tailscaleUnits ++ [ "home-manager-${username}.service" ];
      }
    );

    assertions = [
      {
        assertion = cfg.enable || (cfg.port == null && cfg.tailscaleServePort == null && !cfg.startAtBoot);
        message = "T3 headless server options require modules.dev.llms.t3.enable.";
      }
      {
        assertion = cfg.tailscaleServePort == null || config.services.tailscale.enable;
        message = "T3 Code Tailscale Serve requires services.tailscale.enable.";
      }
    ];

    myhm =
      hm:
      let
        t3Home = "${hm.config.xdg.configHome}/t3";
        desktopHome = "${hm.config.xdg.configHome}/t3-desktop";
        manageDesktop = cfg.desktop.enable && cfg.desktop.manageSettings;
        settingsMerger =
          home: name:
          hm.lib.hm.dag.entryAfter [ "linkGeneration" ] (
            hm.lib.hm.generators.mkImpureConfigMerger {
              inherit pkgs;
              format = "json";
              empty = "{}";
              jqOperation = "$dynamic * $static";
              path = "${home}/userdata/settings.json";
              mode = "600";
              staticSettings = jsonFormat.generate name cfg.settings;
              reader = "${lib.getExe json5} --as-json";
            }
          );
      in
      {
        home.packages = [
          package
        ]
        ++ lib.optional cfg.desktop.enable (pkgs.t3code-desktop.override { t3code = package; });
        home.sessionVariables = {
          T3CODE_HOME = if cfg.enable then t3Home else desktopHome;
          T3CODE_TELEMETRY_ENABLED = "false";
          DO_NOT_TRACK = "1";
        };

        xdg.desktopEntries.t3code = lib.mkIf cfg.desktop.enable {
          name = "T3 Code";
          comment = "Control surface for coding agents";
          exec = ''${pkgs.coreutils}/bin/env "T3CODE_HOME=${desktopHome}" ${
            lib.optionalString (cfg.desktop.port != null) "T3CODE_PORT=${toString cfg.desktop.port} "
          }T3CODE_TELEMETRY_ENABLED=false DO_NOT_TRACK=1 ${package.desktop}/bin/t3code-desktop %U'';
          icon = "t3code";
          categories = [ "Development" ];
          settings.StartupWMClass = "t3code";
        };

        home.activation =
          lib.optionalAttrs cfg.enable {
            t3codeSettings = settingsMerger t3Home "t3code-user-settings";
          }
          // lib.optionalAttrs manageDesktop {
            t3codeDesktopSettings = settingsMerger desktopHome "t3code-desktop-user-settings";
          };

        systemd.user.sessionVariables = lib.mkIf manageDesktop (
          lib.optionalAttrs llms.codex.enable { inherit (hm.config.home.sessionVariables) CODEX_HOME; }
          // lib.optionalAttrs llms.claude.enable {
            inherit (hm.config.home.sessionVariables) CLAUDE_CONFIG_DIR;
          }
        );

        systemd.user.slices.app-t3code-agents.Slice = {
          ManagedOOMMemoryPressure = "kill";
          ManagedOOMMemoryPressureLimit = "60%";
        };

        systemd.user.services.t3code = lib.mkIf cfg.enable {
          Unit = {
            Description = "T3 Code headless server";
            After = [ "network.target" ];
          };
          Service = {
            ExecStart =
              "${lib.getExe' package "t3"} serve"
              + lib.optionalString (cfg.port != null) " --port ${toString cfg.port}"
              + lib.optionalString (
                cfg.tailscaleServePort != null
              ) " --tailscale-serve --tailscale-serve-port ${toString cfg.tailscaleServePort}";
            Environment = [
              "T3CODE_HOME=${t3Home}"
              "T3CODE_TELEMETRY_ENABLED=false"
              "DO_NOT_TRACK=1"
            ]
            ++
              lib.optional (cfg.tailscaleServePort != null)
                "PATH=/run/wrappers/bin:${
                  lib.makeBinPath [ config.services.tailscale.package ]
                }:${hm.config.home.profileDirectory}/bin:/run/current-system/sw/bin";
            Restart = "on-failure";
            RestartSec = 5;
          };
          Install.WantedBy = [ "default.target" ];
        };
      };
  };
}

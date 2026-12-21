{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.modules.dev.llms;
  packages = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system};
  models = import ./models.nix;
  json = pkgs.formats.json { };
  toml = pkgs.formats.toml { };
  wrap =
    name: package: variable: extraArgs:
    if cfg.proxy.enable || extraArgs != [ ] || cfg.launchEnv != "" then
      pkgs.writeShellScriptBin name ''
        ${lib.optionalString cfg.proxy.enable "export ${variable}=tailnet"}
        ${cfg.launchEnv}
        exec ${lib.getExe package} ${lib.escapeShellArgs extraArgs} "$@"
      ''
    else
      package;
  codexPackage = wrap "codex" cfg.codex.package "CLIPROXY_API_KEY" cfg.codex.extraArgs;
  claudePackage = wrap "claude" cfg.claude.package "ANTHROPIC_AUTH_TOKEN" cfg.claude.extraArgs;
in
{
  options.modules.dev.llms = {
    codex.package = lib.mkOption {
      type = lib.types.package;
      default = packages.codex;
      description = "Underlying Codex CLI package.";
    };
    claude.package = lib.mkOption {
      type = lib.types.package;
      default = packages.claude-code;
      description = "Underlying Claude Code package.";
    };
    codex.finalPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      default = codexPackage;
      description = "Codex package with the proxy placeholder key and host arguments.";
    };
    claude.finalPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      default = claudePackage;
      description = "Claude package with the proxy placeholder key and host arguments.";
    };
  };
  config = lib.mkIf (cfg.codex.enable || cfg.claude.enable) {
    modules.dev.llms.codex = lib.mkIf cfg.codex.enable {
      settings = {
        model = lib.mkDefault models.defaults.codex;
      }
      // lib.optionalAttrs cfg.proxy.enable {
        model_provider = "cliproxy";
        model_providers.cliproxy = {
          name = "CLIProxyAPI";
          base_url = "${cfg.proxy.url}/v1";
          wire_api = "responses";
          requires_openai_auth = false;
          supports_websockets = true;
          env_key = "CLIPROXY_API_KEY";
        };
      };
      removeSettings = lib.mkIf cfg.proxy.enable (
        lib.mkAfter [
          [
            "model_providers"
            "cliproxy"
            "experimental_bearer_token"
          ]
        ]
      );
    };
    modules.dev.llms.claude = lib.mkIf cfg.claude.enable {
      settings = {
        model = lib.mkDefault models.defaults.claude;
      }
      // lib.optionalAttrs cfg.proxy.enable {
        env.ANTHROPIC_BASE_URL = cfg.proxy.url;
      };
      removeSettings = lib.mkIf cfg.proxy.enable [
        [
          "env"
          "ANTHROPIC_AUTH_TOKEN"
        ]
        [
          "env"
          "ANTHROPIC_API_KEY"
        ]
      ];
    };
    environment.etc."codex/config.toml" = lib.mkIf (cfg.codex.enable && cfg.codex.systemHooks != { }) {
      source = toml.generate "codex-system-config.toml" { hooks = cfg.codex.systemHooks; };
    };
    myhm =
      hm:
      let
        codexHome = "${hm.config.xdg.configHome}/codex";
        claudeHome = "${hm.config.xdg.configHome}/claude";
        merge =
          format: path: settings: operation:
          hm.lib.hm.generators.mkImpureConfigMerger {
            inherit pkgs format path;
            empty = "{}";
            mode = "600";
            staticSettings =
              (if format == "json" then json else toml).generate "agent-settings.${format}"
                settings;
            jqOperation = operation;
          };
      in
      {
        home.packages =
          lib.optional cfg.codex.enable codexPackage
          ++ lib.optional cfg.claude.enable claudePackage
          ++ lib.optional (cfg.enable && cfg.proxy.enable && cfg.claude.enable) (
            pkgs.writeShellScriptBin "claude-direct" ''
              settings=${lib.escapeShellArg ''{"env":{"ANTHROPIC_BASE_URL":"https://api.anthropic.com","ANTHROPIC_AUTH_TOKEN":""}}''}
              args=()
              while (($#)); do
                if [[ $1 == --settings && $# -gt 1 ]]; then
                  settings=$({ [[ -f $2 ]] && cat "$2" || printf %s "$2"; } | ${lib.getExe pkgs.jq} -c --argjson direct "$settings" '. * $direct')
                  shift 2
                else
                  args+=("$1")
                  shift
                fi
              done
              exec ${lib.getExe claudePackage} --settings "$settings" "''${args[@]}"
            ''
          )
          ++ lib.optional (cfg.enable && cfg.proxy.enable && cfg.codex.enable) (
            pkgs.writeShellScriptBin "codex-direct" ''
              exec ${lib.getExe codexPackage} -c model_provider=openai "$@"
            ''
          );
        home.sessionVariables =
          lib.optionalAttrs cfg.codex.enable { CODEX_HOME = codexHome; }
          // lib.optionalAttrs cfg.claude.enable { CLAUDE_CONFIG_DIR = claudeHome; };
        xdg.configFile =
          lib.optionalAttrs (cfg.codex.enable && cfg.agents.enable && cfg.codex.agents.enable) {
            "codex/AGENTS.md".text = cfg.codex.agents.text;
          }
          // lib.optionalAttrs (cfg.claude.enable && cfg.agents.enable && cfg.claude.agents.enable) {
            "claude/CLAUDE.md".text = cfg.claude.agents.text;
          }
          // lib.optionalAttrs cfg.claude.enable (
            lib.mapAttrs' (name: source: {
              name = "claude/skills/${name}";
              value = { inherit source; };
            }) cfg.claude.plugins
          );
        home.activation =
          lib.optionalAttrs cfg.codex.enable {
            codexSettings = hm.lib.hm.dag.entryAfter [ "linkGeneration" ] (
              merge "toml" "${codexHome}/config.toml" cfg.codex.settings
                "$dynamic * $static | delpaths(${builtins.toJSON cfg.codex.removeSettings})"
            );
          }
          // lib.optionalAttrs cfg.claude.enable {
            claudeSettings = hm.lib.hm.dag.entryAfter [ "linkGeneration" ] (
              merge "json" "${claudeHome}/settings.json" cfg.claude.settings
                "$dynamic * $static | delpaths(${builtins.toJSON cfg.claude.removeSettings})"
            );
          }
          // lib.optionalAttrs (cfg.claude.enable && cfg.claude.state != { }) {
            claudeState = hm.lib.hm.dag.entryAfter [ "linkGeneration" ] (
              merge "json" "${claudeHome}/.claude.json" cfg.claude.state "$dynamic * $static"
            );
          }
          //
            lib.optionalAttrs (cfg.codex.enable && (cfg.codex.plugins != [ ] || cfg.codex.marketplaces != [ ]))
              {
                codexLocalSkills = hm.lib.hm.dag.entryAfter [ "codexSettings" ] ''
                  if [[ -v DRY_RUN ]]; then
                    echo "Would install declared Codex plugins"
                  else
                    ${lib.concatMapStringsSep "\n" (
                      source:
                      let
                        codex = "CODEX_HOME=${lib.escapeShellArg codexHome} ${lib.getExe cfg.codex.package}";
                        root = lib.escapeShellArg (toString source);
                      in
                      # Codex refuses to re-add a marketplace name from a new store path, and keeps a
                      # cached plugin whose version is unchanged, so replace the marketplace each time.
                      ''
                        ${codex} plugin marketplace remove "$(${lib.getExe pkgs.jq} -r .name ${root}/.agents/plugins/marketplace.json)" >/dev/null 2>&1 || true
                        ${codex} plugin marketplace add ${root} --json >/dev/null
                      ''
                    ) cfg.codex.marketplaces}
                    ${lib.concatMapStringsSep "\n" (
                      selector:
                      "CODEX_HOME=${lib.escapeShellArg codexHome} ${lib.getExe cfg.codex.package} plugin add ${lib.escapeShellArg selector} --json >/dev/null"
                    ) cfg.codex.plugins}
                  fi
                '';
              };
      };
  };
}

{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.dev.llms;
  json = pkgs.formats.json { };
  extraFiles = lib.mkOption {
    type = lib.types.listOf lib.types.path;
    default = [ ];
    description = "Markdown files appended to the agent instructions, in order.";
  };
  instructionOptions =
    label: filename:
    lib.mkOption {
      default = { };
      description = "Global instructions rendered to ${filename}.";
      type = lib.types.submodule (
        { config, ... }:
        {
          options = {
            inherit extraFiles;
            enable = lib.mkOption {
              type = lib.types.bool;
              default = true;
              description = "Manage ${filename}.";
            };
            preamble = lib.mkOption {
              type = lib.types.lines;
              default = "# ${label} Defaults\n\nThese instructions apply to every ${label} session for this user.";
              description = "Text rendered at the start of ${filename}.";
            };
            extraText = lib.mkOption {
              type = lib.types.lines;
              default = "";
              description = "Additional text appended to ${filename}.";
            };
            text = lib.mkOption {
              type = lib.types.str;
              readOnly = true;
              default = lib.concatStringsSep "\n\n" (
                lib.filter (s: s != "") (
                  [
                    cfg.agents.preamble
                    config.preamble
                    cfg.agents.extraText
                    config.extraText
                  ]
                  ++ map builtins.readFile (cfg.agents.extraFiles ++ config.extraFiles)
                )
              );
              description = "Rendered ${filename}: the shared instructions, then these.";
            };
          };
        }
      );
    };
  toolOptions = {
    extraArgs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Host-declared arguments passed by the client launcher.";
    };
    enable = lib.mkOption {
      type = lib.types.bool;
      default = cfg.enable;
      description = "Enable this agent on this host.";
    };
    removeSettings = lib.mkOption {
      type = lib.types.listOf (lib.types.listOf lib.types.str);
      default = [ ];
      description = "Host-declared nested setting paths removed during mutable configuration merging.";
    };
    settings = lib.mkOption {
      inherit (json) type;
      default = { };
      description = "Tool-native settings, merged deeply across modules. Never include secret values.";
    };
  };
in
{
  options.modules.dev.llms = {
    agents = {
      inherit extraFiles;
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Manage global instruction files for enabled agents.";
      };
      preamble = lib.mkOption {
        type = lib.types.lines;
        default = "";
        description = "Common preamble rendered before each tool's instructions.";
      };
      extraText = lib.mkOption {
        type = lib.types.lines;
        default = "";
        description = "Shared instruction text supplied by the consuming NixOS configuration.";
      };
    };
    antigravity.agents = instructionOptions "Antigravity" "~/.gemini/config/AGENTS.md";
    antigravity.plugins = lib.mkOption {
      type = lib.types.attrsOf lib.types.path;
      default = { };
      description = "Antigravity plugin directories keyed by name. The agy launcher links them into config/plugins in the GEMINI_HOME that T3 gives Antigravity.";
    };
    antigravity.mcpServers = lib.mkOption {
      inherit (json) type;
      default = { };
      description = "MCP servers the agy launcher merges into mcp_config.json in the GEMINI_HOME that T3 gives Antigravity, keeping servers added there by hand.";
    };
    antigravity.hooks = lib.mkOption {
      inherit (json) type;
      default = { };
      description = "Antigravity hooks.json bundles keyed by name. The agy launcher links them into the GEMINI_HOME that T3 gives Antigravity.";
    };
    launchEnv = lib.mkOption {
      type = lib.types.lines;
      default = "";
      description = "Shell lines the claude, codex and pi launchers run before they start the agent, to set its environment.";
    };
    proxy = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Route agents through CLIProxyAPI.";
      };
      url = lib.mkOption {
        type = lib.types.str;
        apply = lib.removeSuffix "/";
        default = "https://moot-llm.${config.repo.secrets.global.domain.tailnet}";
        defaultText = lib.literalExpression ''"https://moot-llm.''${config.repo.secrets.global.domain.tailnet}"'';
        description = "Proxy root URL, without /v1. Override for other proxy hosts.";
      };
    };
    skills = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Sync and bind harness-plugins skills via harness-plugins-sync.";
      };
    };
    pi = toolOptions // {
      agents = instructionOptions "Pi" "Pi AGENTS.md";
      models = lib.mkOption {
        type = lib.types.attrs;
        default = { };
        description = "Pi models.json overrides shared by the pi and pi-t3 instances.";
      };
    };
    claude = toolOptions // {
      agents = instructionOptions "Claude" "~/.config/claude/CLAUDE.md";
      plugins = lib.mkOption {
        type = lib.types.attrsOf (
          lib.types.oneOf [
            lib.types.path
            lib.types.str
            lib.types.package
          ]
        );
        default = { };
        description = "Additional personal Claude plugin directories keyed by installation name.";
      };
      state = lib.mkOption {
        inherit (json) type;
        default = { };
        description = "Settings merged into Claude's mutable state file .claude.json, such as user-scope mcpServers.";
      };
    };
    codex = toolOptions // {
      agents = instructionOptions "Codex" "~/.config/codex/AGENTS.md";
      marketplaces = lib.mkOption {
        type = lib.types.listOf (
          lib.types.oneOf [
            lib.types.path
            lib.types.str
            lib.types.package
          ]
        );
        default = [ ];
        description = "Additional local marketplace directories registered through the Codex CLI.";
      };
      plugins = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Additional plugin@marketplace selectors installed through the Codex CLI.";
      };
      systemHooks = lib.mkOption {
        type = lib.types.attrsOf (lib.types.listOf json.type);
        default = { };
        description = "Hook matcher groups by event, written to /etc/codex/config.toml, which Codex trusts without per-user approval. Codex reads that file for every account.";
      };
    };
  };
}

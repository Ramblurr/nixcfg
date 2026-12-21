{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.dev.llms;
  models = import ../../modules/dev/llms/models.nix;
  configHome = "${config.modules.users.primaryUser.homeDirectory}/.config";
  t3Settings = {
    enableProviderUpdateChecks = false;
    providerInstances = {
      claudeAgent = {
        driver = "claudeAgent";
        enabled = true;
        config.homePath = "${configHome}/claude";
      };
      codex = {
        driver = "codex";
        enabled = true;
        config.homePath = "${configHome}/codex";
      };
      pi = {
        driver = "pi";
        enabled = false;
      };
      antigravity = {
        driver = "antigravity";
        enabled = false;
      };
    };
  };
in
{
  modules.dev.llms = {
    agents.enable = false;
    proxy.enable = true;
    codex = {
      enable = true;
      settings = {
        model = models.defaults.codex;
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
      removeSettings = [
        [
          "model_providers"
          "cliproxy"
          "experimental_bearer_token"
        ]
      ];
    };
    claude = {
      enable = true;
      settings = {
        model = models.defaults.claude;
        env.ANTHROPIC_BASE_URL = cfg.proxy.url;
      };
      removeSettings = [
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
    t3 = {
      enable = true;
      desktop.enable = true;
      settings = t3Settings;
    };
  };

  myhm = hm: {
    systemd.user.sessionVariables = {
      inherit (hm.config.home.sessionVariables) CODEX_HOME CLAUDE_CONFIG_DIR;
    };
    home.activation.t3codeDesktopSettings = hm.lib.hm.dag.entryAfter [ "linkGeneration" ] (
      hm.lib.hm.generators.mkImpureConfigMerger {
        inherit pkgs;
        format = "json";
        empty = "{}";
        jqOperation = "$dynamic * $static";
        path = "${hm.config.xdg.configHome}/t3-desktop/userdata/settings.json";
        mode = "600";
        staticSettings = (pkgs.formats.json { }).generate "t3code-desktop-user-settings" cfg.t3.settings;
        reader = "${lib.getExe (pkgs.python3Packages.toPythonApplication pkgs.python3Packages.json5)} --as-json";
      }
    );
  };
}

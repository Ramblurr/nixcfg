{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  evaluateSystem =
    overrides:
    lib.evalModules {
      specialArgs = { inherit inputs pkgs; };
      modules = [
        ../modules/dev/llms/agents.nix
        ../modules/dev/llms/clients.nix
        ../modules/dev/llms/hindsight.nix
        ../modules/dev/llms/pi.nix
        ../modules/dev/llms/plugins-sync.nix
        ../modules/dev/llms/profile.nix
        (
          { lib, ... }:
          {
            options = {
              myhm = lib.mkOption { type = lib.types.deferredModule; };
              modules.dev.llms.enable = lib.mkEnableOption "agents";
              modules.dev.llms.onepasswordConnect = {
                tokenFile = lib.mkOption {
                  type = lib.types.nullOr lib.types.str;
                  default = null;
                };
                package = lib.mkOption {
                  type = lib.types.package;
                  default = pkgs.hello;
                };
              };
              repo.secrets.global.domain.tailnet = lib.mkOption {
                type = lib.types.str;
                default = "example.test";
              };
              repo.secrets.global.domain.home = lib.mkOption {
                type = lib.types.str;
                default = "home.test";
              };
              assertions = lib.mkOption {
                type = lib.types.listOf lib.types.attrs;
                default = [ ];
              };
              environment = lib.mkOption { type = lib.types.anything; };
              modules.dev.llms.t3 = lib.mkOption { type = lib.types.anything; };
              modules.users.primaryUser.homeDirectory = lib.mkOption { default = "/home/test"; };
              modules.users.primaryUser.username = lib.mkOption { default = "test"; };
            };
            config.modules.dev.llms = lib.recursiveUpdate {
              enable = true;
              pi.package = pkgs.hello;
            } overrides;
          }
        )
      ];
    };
  evaluate =
    overrides:
    (inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        (evaluateSystem overrides).config.myhm
        {
          home.username = "test";
          home.homeDirectory = "/home/test";
          home.stateVersion = "26.05";
        }
      ];
    }).config;

  # Records each Codex CLI call so the test can check what the activation asked of it.
  loggingCodex = pkgs.writeShellScriptBin "codex" ''echo "$*" >> "$CODEX_HOME/calls"'';
  marketplace = pkgs.writeTextDir ".agents/plugins/marketplace.json" (
    builtins.toJSON {
      name = "fixture";
      plugins = [ ];
    }
  );

  # Every instruction source is set, so the expected text pins their order and the dropped empties.
  configured = evaluate {
    agents = {
      preamble = "Shared preamble.";
      extraText = "Shared rule.";
      extraFiles = [ (builtins.toFile "shared.md" "Shared file.") ];
    };
    codex.agents = {
      preamble = "Codex preamble.";
      extraText = "Codex rule.";
      extraFiles = [ (builtins.toFile "codex.md" "Codex file.") ];
    };
    claude.agents.preamble = "";
    pi.agents.preamble = "Pi preamble.";
    pi.settings = {
      theme = "shared-theme";
      quietStartup = true;
    };
    pi.instances = {
      pi = { };
      pi-t3.settings.theme = "t3-theme";
    };
    codex = {
      package = loggingCodex;
      marketplaces = [ marketplace ];
      plugins = [ "my@fixture" ];
      settings.model = "fixture-model";
      removeSettings = [
        [
          "model_providers"
          "legacy"
        ]
      ];
    };
    claude = {
      settings.env.ANTHROPIC_BASE_URL = "https://proxy.example.test";
      removeSettings = [
        [
          "env"
          "ANTHROPIC_AUTH_TOKEN"
        ]
      ];
    };
  };
  instructionsOff = evaluate { agents.enable = false; };
  codexInstructionsOff = evaluate { codex.agents.enable = false; };

  codexWrapper =
    let
      config = evaluate {
        claude.enable = false;
        proxy = {
          enable = true;
          url = "https://proxy.example.test:8317/";
        };
        codex.extraArgs = [ "--fixture-argument" ];
        codex.package = pkgs.writeShellScriptBin "codex" ''
          test "$1" = --fixture-argument || exit 1
          test "$CLIPROXY_API_KEY" = tailnet || exit 1
          echo invoked
        '';
      };
    in
    lib.getExe (lib.findFirst (p: (p.name or "") == "codex") null config.home.packages);

  profileSystem = evaluateSystem {
    profile.enable = true;
    proxy.enable = true;
  };
  profile = profileSystem.config.modules.dev.llms;
  profileHm =
    (inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        profileSystem.config.myhm
        {
          home.username = "test";
          home.homeDirectory = "/home/test";
          home.stateVersion = "26.05";
        }
      ];
    }).config;
  generatedSyncConfig =
    pkgs.writeText "ol-plugins-sync-config.edn"
      profileHm.xdg.configFile."ol-plugins-sync/config.edn".text;
  codexSystemHook = builtins.readFile profileSystem.config.environment.etc."codex/config.toml".source;
  cliproxyModelIds = map (model: model.id) profile.pi.instances.pi.models.providers.cliproxy.models;
  rpcProfile =
    (evaluateSystem {
      profile = {
        enable = true;
        piProviderCredentials.subq = "op://fixture/subq/key";
        piProxyExtraModels = [
          (
            (import ../modules/dev/llms/models.nix).subq.savant
            // {
              baseUrl = "http://proxy.invalid/configured/v1";
            }
          )
          {
            id = "fixture-mistral";
            api = "mistral-conversations";
          }
        ];
      };
      proxy = {
        enable = true;
        url = "http://proxy.invalid";
      };
    }).config.modules.dev.llms;
  rpcProfiles = pkgs.writeText "pi-proxy-rpc-profiles.json" (
    builtins.toJSON (
      lib.mapAttrs (_: instance: {
        inherit (instance) models;
        settings = {
          inherit (instance.settings) defaultProvider defaultModel;
          packages = lib.filter (package: package == toString pkgs.pi-subq) instance.settings.packages;
        };
      }) rpcProfile.pi.instances
    )
  );
  pi = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.pi.override { useBun = false; };

  printEnv =
    name:
    pkgs.writeShellScriptBin name ''
      echo "token=''${HINDSIGHT_API_TOKEN:-} key=''${HINDSIGHT_API_KEY:-} disabled=''${HINDSIGHT_DISABLED:-} epimetheus=''${EPIMETHEUS_ENABLED:-}"
    '';
  memorySystem =
    opRead:
    evaluateSystem {
      profile.enable = true;
      proxy.enable = true;
      onepasswordConnect = {
        tokenFile = "/run/fixture-token";
        package = pkgs.writeShellScriptBin "op-read-llm" opRead;
      };
      claude.package = printEnv "claude";
      codex.package = printEnv "codex";
      pi.package = lib.mkForce (printEnv "pi");
    };
  memory = memorySystem ''test "$1" = op://LLM/Hindsight/credential && echo fixture-key'';
  memoryReadFails = memorySystem "echo leaked-key; exit 1";
  memoryHm =
    (inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        memory.config.myhm
        {
          home.username = "test";
          home.homeDirectory = "/home/test";
          home.stateVersion = "26.05";
        }
      ];
    }).config;
  launchers =
    system:
    let
      llms = system.config.modules.dev.llms;
    in
    map lib.getExe [
      llms.claude.finalPackage
      llms.codex.finalPackage
      llms.pi.finalPackage
    ];
  memoryCodexSystem = memory.config.environment.etc."codex/config.toml".source;
  memoryActivation = name: pkgs.writeText name memoryHm.home.activation.${name}.data;
  memoryFile = name: pkgs.writeText "memory-file" memoryHm.home.file.${name}.text;

  activation = name: pkgs.writeText name configured.home.activation.${name}.data;
  piFile = instance: name: configured.home.file."/home/test/.config/${instance}/agent/${name}".text;
in
assert
  configured.xdg.configFile."codex/AGENTS.md".text
  == "Shared preamble.\n\nCodex preamble.\n\nShared rule.\n\nCodex rule.\n\nShared file.\n\nCodex file.";
assert
  configured.xdg.configFile."claude/CLAUDE.md".text
  == "Shared preamble.\n\nShared rule.\n\nShared file.";
assert
  piFile "pi" "AGENTS.md" == "Shared preamble.\n\nPi preamble.\n\nShared rule.\n\nShared file.";
assert piFile "pi-t3" "AGENTS.md" == piFile "pi" "AGENTS.md";
assert
  lib.getAttrs [ "theme" "quietStartup" ] (builtins.fromJSON (piFile "pi" "settings.json")) == {
    theme = "shared-theme";
    quietStartup = true;
  };
assert
  lib.getAttrs [ "theme" "quietStartup" ] (builtins.fromJSON (piFile "pi-t3" "settings.json")) == {
    theme = "t3-theme";
    quietStartup = true;
  };
assert !(instructionsOff.xdg.configFile ? "codex/AGENTS.md");
assert !(instructionsOff.xdg.configFile ? "claude/CLAUDE.md");
assert !(codexInstructionsOff.xdg.configFile ? "codex/AGENTS.md");
assert codexInstructionsOff.xdg.configFile ? "claude/CLAUDE.md";
assert !(instructionsOff.home.activation ? codexLocalSkills);
assert lib.all (instance: lib.elem instance.settings.defaultModel cliproxyModelIds) (
  lib.attrValues profile.pi.instances
);
assert lib.all (
  instance:
  let
    savant = lib.findFirst (
      model: model.id == "subq-savant-1.4"
    ) null instance.models.providers.cliproxy.models;
  in
  savant.api == "openai-completions"
  &&
    savant.cost == {
      input = 0.10;
      output = 0.50;
      cacheRead = 0.01;
      cacheWrite = 0;
    }
) (lib.attrValues rpcProfile.pi.instances);
assert lib.all (id: lib.elem id cliproxyModelIds) [
  "subq-savant-1.4"
  "mistral-large-4"
];
# Every model comes from Nix; no profile loads a discovery extension.
assert lib.all (
  instance:
  lib.elem (toString pkgs.pi-subq) instance.settings.packages
  && !(lib.any (package: lib.hasInfix "pi-cliproxy" (toString package)) instance.settings.packages)
  && instance.settings.defaultTools == [ "+codemode" ]
) (lib.attrValues rpcProfile.pi.instances);
assert lib.all (
  model: lib.hasPrefix "http://proxy.invalid" model.baseUrl
) rpcProfile.pi.instances.pi.models.providers.cliproxy.models;
assert profile.codex.settings.model_providers.cliproxy.env_key == "CLIPROXY_API_KEY";
assert lib.hasSuffix "/bin/agy" profile.t3.settings.providerInstances.antigravity.config.binaryPath;
assert lib.elem [
  "model_providers"
  "cliproxy"
  "experimental_bearer_token"
] profile.codex.removeSettings;
assert lib.elem [ "env" "ANTHROPIC_AUTH_TOKEN" ] profile.claude.removeSettings;
assert profile.claude.settings.env.ANTHROPIC_BASE_URL == profile.proxy.url;
assert profile.claude.settings.promptCacheTtl == "1h";
assert !profile.claude.settings.autoMemoryEnabled;
assert !profile.codex.settings.features.memories;
assert profile.pluginsSync.enable;
assert profile.claude.plugins == { };
assert profile.codex.plugins == [ ];
assert profile.codex.marketplaces == [ ];
assert lib.elem "/home/test/.local/share/ol-plugins-sync/profiles/pi-cli"
  profile.pi.instances.pi.settings.packages;
assert lib.elem "/home/test/.local/share/ol-plugins-sync/profiles/pi"
  profile.pi.instances.pi-t3.settings.packages;
assert lib.hasInfix
  "/home/test/.local/share/ol-plugins-sync/packs/harness-plugins/active/plugins/pstack/hooks/session-start.sh"
  codexSystemHook;
assert profileHm.systemd.user.timers ? harness-plugins-sync;
assert lib.elem "modern-web-guidance@googlechrome" profile.pluginsSync.defaultPlugins;
assert !profile.hindsight.enable;
assert lib.all (instance: lib.last instance.settings.packages == toString pkgs.epimetheus) (
  lib.attrValues memoryHm.programs.pi.instances
);
assert lib.hasInfix "Verify remembered technical facts"
  memoryHm.xdg.configFile."claude/CLAUDE.md".text;
assert lib.hasInfix "Verify remembered technical facts"
  memoryHm.xdg.configFile."codex/AGENTS.md".text;
assert lib.hasInfix "Verify remembered technical facts"
  memoryHm.home.file."/home/test/.config/pi/agent/AGENTS.md".text;
assert memoryHm.xdg.configFile ? "claude/skills/hindsight-coding-agent";
assert memory.config.environment.etc ? "codex/skills/hindsight-coding-agent";
assert profileHm.home.sessionVariables.DISABLE_TELEMETRY == "1";
assert profileHm.systemd.user.sessionVariables.DISABLE_TELEMETRY == "1";
assert lib.elem "DISABLE_TELEMETRY=1" profileHm.systemd.user.services.t3code.Service.Environment;
pkgs.runCommand "llm-agents-test"
  {
    nativeBuildInputs = [
      pkgs.bash
      pkgs.jaq
      pkgs.jq
      pkgs.python3
    ];
  }
  ''
    set -euo pipefail

    # The launcher passes the placeholder proxy key and extra arguments.
    test "$(${codexWrapper})" = invoked

    errorEcho() { echo "$@" >&2; }
    export -f errorEcho
    home="$TMPDIR/home"
    mkdir -p "$home/.config/claude" "$home/.config/codex"
    printf '%s\n' '{"customSetting":true,"env":{"ANTHROPIC_AUTH_TOKEN":"old-token"}}' > "$home/.config/claude/settings.json"
    printf '%s\n' '[projects."/example"]' 'trust_level="trusted"' '[model_providers.legacy]' 'base_url="old"' > "$home/.config/codex/config.toml"
    chmod 600 "$home/.config/"{claude/settings.json,codex/config.toml}
    for script in ${activation "claudeSettings"} ${activation "codexSettings"} ${activation "codexLocalSkills"}; do
      sed "s|/home/test|$home|g" "$script" > activate.sh
      bash activate.sh
    done

    # Settings merge into the user's file, keep their own keys, and drop the removed paths.
    jq -e '.customSetting and .env.ANTHROPIC_AUTH_TOKEN == null and .env.ANTHROPIC_BASE_URL == "https://proxy.example.test"' "$home/.config/claude/settings.json"
    jaq --from toml -e '.model == "fixture-model" and .projects["/example"].trust_level == "trusted" and .model_providers.legacy == null' "$home/.config/codex/config.toml"

    # Each marketplace is replaced by name, then the declared plugins are installed.
    printf '%s\n' \
      'plugin marketplace remove fixture' \
      'plugin marketplace add ${marketplace} --json' \
      'plugin add my@fixture --json' > expected-calls
    diff expected-calls "$home/.config/codex/calls"

    # Each launcher reads the key into both variables, and a failed read starts the agent
    # with memory off and without printing what the reader wrote.
    for launcher in ${lib.escapeShellArgs (launchers memory)}; do
      test "$("$launcher")" = "token=fixture-key key=fixture-key disabled= epimetheus="
    done
    for launcher in ${lib.escapeShellArgs (launchers memoryReadFails)}; do
      "$launcher" > launch.out 2>&1
      grep -qx "token= key= disabled=1 epimetheus=false" launch.out
      if grep -q leaked-key launch.out; then exit 1; fi
    done

    # Codex trusts hooks only from /etc/codex/config.toml: pstack and Hindsight share it.
    jaq --from toml -e '
      (.hooks.SessionStart | length) == 2
      and (.hooks.SessionStart[0].hooks[0].command | contains("pstack/hooks/session-start.sh"))
      and ([.hooks.SessionStart[1], .hooks.UserPromptSubmit[0], .hooks.Stop[0]]
        | map(.hooks[0] | [(.command | test("dist/codex-(sessionstart-hook|hook|stop-hook)[.]js$")), .timeout])
        == [[true, 30], [true, 30], [true, 60]])' ${memoryCodexSystem}

    # The MCP server merges beside the user's own .claude.json state and the other servers.
    memoryHome="$TMPDIR/memory-home"
    mkdir -p "$memoryHome/.config/claude" "$memoryHome/.config/codex"
    printf '%s\n' '{"numStartups":3,"mcpServers":{"mine":{"command":"x"}}}' > "$memoryHome/.config/claude/.claude.json"
    chmod 600 "$memoryHome/.config/claude/.claude.json"
    for script in ${memoryActivation "claudeState"} ${memoryActivation "claudeSettings"} ${memoryActivation "codexSettings"}; do
      sed "s|/home/test|$memoryHome|g" "$script" > activate.sh
      bash activate.sh
    done
    jq -e '.numStartups == 3 and .mcpServers.mine.command == "x"
      and .mcpServers.hindsight.env.HINDSIGHT_MCP_HARNESS == "claude-code"
      and (.mcpServers.hindsight.args[0] | endswith("dist/mcp-server.js"))' "$memoryHome/.config/claude/.claude.json"
    jq -e '[.hooks.SessionStart, .hooks.UserPromptSubmit, .hooks.Stop]
      | map(.[0].hooks[0] | (.command | test("dist/claude-(sessionstart-hook|hook|stop-hook)[.]js$")), .timeout)
      == [true, 30, true, 30, true, 60]' "$memoryHome/.config/claude/settings.json"
    jaq --from toml -e '.mcp_servers.hindsight.env.HINDSIGHT_MCP_HARNESS == "codex"
      and .mcp_servers.hindsight.env_vars == ["HINDSIGHT_API_TOKEN", "HINDSIGHT_DISABLED"]
      and .mcp_servers["plannotator-inbox"] != null' "$memoryHome/.config/codex/config.toml"

    jq -e '.apiUrl == "https://hindsight.home.test/hindsight-api" and .bankId == "main"
      and .manageBankConfig == false and .recallTagsMatch == "any_strict"
      and .retainTags == ["user:me", "project:{gitProject}"]
      and .paths["/home/test/nixcfg-private"] == {
        retainTags: ["user:me", "project:nixcfg"],
        retainMetadata: {repo: "nixcfg"},
        recallTags: ["memory_scope:general", "project:nixcfg"]
      }' \
      ${memoryFile ".hindsight/coding-agent.json"}

    # pi takes the alias from the checkout's project config, written only where the checkout exists.
    aliasHome="$TMPDIR/alias-home"
    mkdir -p "$aliasHome/nixcfg-private/.git"
    sed "s|/home/test|$aliasHome|g" ${memoryActivation "epimetheusProjectNames"} > activate.sh
    bash -c 'run() { "$@"; }; source activate.sh'
    jq -e '.projectName == "nixcfg"' "$aliasHome/nixcfg-private/.pi/epimetheus/config.jsonc"
    sed "s|/home/test|$TMPDIR/no-checkout|g" ${memoryActivation "epimetheusProjectNames"} > activate.sh
    bash -c 'run() { "$@"; }; source activate.sh'
    test ! -e "$TMPDIR/no-checkout"
    for instance in pi pi-t3; do
      jq -e '.bankId == "main" and .constantTags == ["user:me", "harness:pi"]' \
        "${
          pkgs.linkFarm "epimetheus-configs" {
            pi = memoryFile "/home/test/.config/pi/agent/epimetheus/config.jsonc";
            pi-t3 = memoryFile "/home/test/.config/pi-t3/agent/epimetheus/config.jsonc";
          }
        }/$instance"
    done

    python3 ${./pi-proxy-rpc.py} ${lib.getExe pi} ${rpcProfiles}

    # The Nix-generated ol-plugins-sync/config.edn validates against harness-plugins-sync.
    HOME="$home" ${lib.getExe pkgs.harness-plugins-sync} config --config ${generatedSyncConfig} --json \
      | jq -e '.["config-exists?"] == true and (.["resolved-profiles"] | any(.id == "pi-cli" and .harness == "pi"))'

    touch "$out"
  ''

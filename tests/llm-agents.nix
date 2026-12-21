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
        ../modules/dev/llms/t3.nix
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
              services = lib.mkOption { type = lib.types.anything; };
              systemd = lib.mkOption { type = lib.types.anything; };
              users = lib.mkOption { type = lib.types.anything; };
              modules.users.primaryUser.homeDirectory = lib.mkOption { default = "/home/test"; };
              modules.users.primaryUser.username = lib.mkOption { default = "test"; };
              modules.users.primaryUser.uid = lib.mkOption { default = 1000; };
            };
            config.modules.dev.llms = lib.recursiveUpdate {
              enable = true;
              pi.package = pkgs.hello;
            } overrides;
          }
        )
      ];
    };
  homeOf =
    system:
    (inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        system.config.myhm
        {
          home.username = "test";
          home.homeDirectory = "/home/test";
          home.stateVersion = "26.05";
        }
      ];
    }).config;
  evaluate = overrides: homeOf (evaluateSystem overrides);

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
    t3.desktop.enable = true;
  };
  profile = profileSystem.config.modules.dev.llms;
  profileHm = homeOf profileSystem;
  generatedSyncConfig =
    pkgs.writeText "ol-plugins-sync-config.edn"
      profileHm.xdg.configFile."ol-plugins-sync/config.edn".text;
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
  memoryHm = homeOf memory;
  memoryLoopback = memory.extendModules {
    modules = [ { modules.dev.llms.hindsight.apiUrl = lib.mkForce "http://127.0.0.1:18765"; } ];
  };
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

  antigravityProfile =
    overrides:
    let
      system = evaluateSystem (
        lib.recursiveUpdate {
          profile.enable = true;
          antigravity.package = pkgs.writeShellScriptBin "agy" "echo agy-ok";
        } overrides
      );
      home = homeOf system;
    in
    {
      launcher = lib.getExe system.config.modules.dev.llms.antigravity.finalPackage;
      inherit home;
      files = home.home.file;
    };
  antigravity = antigravityProfile {
    antigravity.agents.extraText = "Antigravity-only rule.";
  };
  antigravityOff = map antigravityProfile [
    { agents.enable = false; }
    { antigravity.agents.enable = false; }
  ];
  antigravityAgents = home: home.home.file.".gemini/config/AGENTS.md".source;

  minimalOverrides = {
    enable = false;
    agents.enable = false;
    proxy.enable = true;
    codex.enable = true;
    claude.enable = true;
    t3 = {
      enable = true;
      desktop.enable = true;
    };
  };
  minimalSystem = evaluateSystem minimalOverrides;
  minimal = minimalSystem.config.modules.dev.llms;
  minimalHm = homeOf minimalSystem;
  minimalActivation = name: pkgs.writeText name minimalHm.home.activation.${name}.data;
  noClaudeSystem = evaluateSystem (lib.recursiveUpdate minimalOverrides { claude.enable = false; });
  noClaude = noClaudeSystem.config.modules.dev.llms;
  noClaudeHm = homeOf noClaudeSystem;
  direct = (evaluateSystem { profile.enable = true; }).config.modules.dev.llms;
  inherit ((import ../modules/dev/llms/models.nix)) defaults;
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
assert lib.all (model: lib.elem model cliproxyModelIds) (
  map (defaults: defaults.pi) [
    (import ../modules/dev/llms/models.nix).defaults
    (import ../modules/dev/llms/models.nix).memberDefaults
  ]
);
assert lib.all (id: lib.elem id cliproxyModelIds) [
  "claude-opus-5-6"
  "claude-sonnet-5-6"
];
assert lib.all (instance: instance.settings.defaultTools == [ "+codemode" ]) (
  lib.attrValues rpcProfile.pi.instances
);
assert lib.all (
  model: lib.hasPrefix "http://proxy.invalid" model.baseUrl
) rpcProfile.pi.instances.pi.models.providers.cliproxy.models;
assert profile.claude.settings.env.ANTHROPIC_BASE_URL == profile.proxy.url;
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
assert lib.all (text: !(lib.hasInfix "Antigravity-only rule." text)) [
  antigravity.home.xdg.configFile."claude/CLAUDE.md".text
  antigravity.home.xdg.configFile."codex/AGENTS.md".text
  antigravity.files."/home/test/.config/pi/agent/AGENTS.md".text
];
assert lib.all (profile: !(profile.files ? ".gemini/config/AGENTS.md")) antigravityOff;
assert
  profileHm.systemd.user.timers.harness-plugins-sync.Timer == {
    OnCalendar = "*:0/15";
    Persistent = true;
  };
assert !(profileHm.systemd.user.services.harness-plugins-sync.Unit ? After);
assert profile.codex.settings.model_provider == "cliproxy";
assert profile.codex.settings.model_providers.cliproxy.base_url == "${profile.proxy.url}/v1";
assert profile.t3.settings.providerInstances.pi.enabled;
assert profile.t3.settings.providerInstances.antigravity.enabled;
assert
  profile.t3.settings.providerInstances.antigravity.config.binaryPath
  == lib.getExe profile.antigravity.finalPackage;
assert profile.t3.settings.storageCleanup.worktreeOnMerge;
assert profileHm.home.activation ? t3codeSettings;
assert !(profileHm.home.activation ? t3codeDesktopSettings);
assert !(profileHm.systemd.user.sessionVariables ? CODEX_HOME);
assert
  direct.codex.settings.model_provider == "openai" && !(direct.codex.settings ? model_providers);
assert !(direct.claude.settings.env ? ANTHROPIC_BASE_URL);
assert builtins.elem [ "model_providers" "cliproxy" ] direct.codex.removeSettings;
assert builtins.elem [ "env" "ANTHROPIC_BASE_URL" ] direct.claude.removeSettings;
assert minimal.codex.settings.model == defaults.codex;
assert minimal.claude.settings.model == defaults.claude;
assert !(minimal.codex.settings ? approval_policy || minimal.codex.settings ? sandbox_mode);
assert !(minimal.claude.settings ? editorMode);
assert !(minimal.t3.settings ? storageCleanup);
assert minimal.codex.settings.model_providers.cliproxy.base_url == "${minimal.proxy.url}/v1";
assert
  minimal.t3.settings.providerInstances.claudeAgent.config.homePath
  == minimalHm.systemd.user.sessionVariables.CLAUDE_CONFIG_DIR;
assert
  minimal.t3.settings.providerInstances.codex.config.homePath
  == minimalHm.systemd.user.sessionVariables.CODEX_HOME;
assert !noClaude.t3.settings.providerInstances.claudeAgent.enabled;
assert noClaude.t3.settings.providerInstances.codex.enabled;
assert noClaudeHm.systemd.user.sessionVariables.CODEX_HOME == "/home/test/.config/codex";
assert !(noClaudeHm.systemd.user.sessionVariables ? CLAUDE_CONFIG_DIR);
pkgs.runCommand "llm-agents-test"
  {
    nativeBuildInputs = [
      pkgs.bash
      pkgs.git
      pkgs.jaq
      pkgs.jq
      pkgs.python3
    ];
  }
  ''
    set -euo pipefail

    # The launcher passes the placeholder proxy key and extra arguments.
    test "$(${codexWrapper})" = invoked

    for agents in ${antigravityAgents profileHm} ${antigravityAgents memoryHm}; do
      grep -qx '# Antigravity Defaults' "$agents"
    done
    grep -qx 'Antigravity-only rule.' ${antigravityAgents antigravity.home}
    grep -qF 'Verify remembered technical facts' ${antigravityAgents memoryHm}

    geminiHome="$TMPDIR/gemini-home"
    test "$(GEMINI_HOME="$geminiHome" ${antigravity.launcher})" = agy-ok
    test "$(readlink "$geminiHome/config/AGENTS.md")" = ${
      antigravity.files.".gemini/config/AGENTS.md".source
    }
    handHome="$TMPDIR/hand-written-gemini-home"
    mkdir -p "$handHome/config"
    echo mine > "$handHome/config/AGENTS.md"
    test "$(GEMINI_HOME="$handHome" ${antigravity.launcher} 2> agy.err)" = agy-ok
    test ! -L "$handHome/config/AGENTS.md"
    grep -qx mine "$handHome/config/AGENTS.md"
    grep -qF "agy: $handHome/config/AGENTS.md is not a link to the Nix instructions" agy.err

    userLinkHome="$TMPDIR/user-link-gemini-home"
    mkdir -p "$userLinkHome/config"
    userAgents="$TMPDIR/user-agents.md"
    echo custom-link > "$userAgents"
    ln -s "$userAgents" "$userLinkHome/config/AGENTS.md"
    test "$(GEMINI_HOME="$userLinkHome" ${antigravity.launcher} 2> agy-link.err)" = agy-ok
    test "$(readlink "$userLinkHome/config/AGENTS.md")" = "$userAgents"
    grep -qF "agy: $userLinkHome/config/AGENTS.md is not a link to the Nix instructions" agy-link.err

    for launcher in ${lib.escapeShellArgs (map (profile: profile.launcher) antigravityOff)}; do
      offHome=$(mktemp -d)
      test "$(GEMINI_HOME="$offHome" "$launcher")" = agy-ok
      test ! -e "$offHome/config/AGENTS.md"

      test "$(GEMINI_HOME="$offHome" ${antigravity.launcher})" = agy-ok
      test -L "$offHome/config/AGENTS.md"
      test "$(GEMINI_HOME="$offHome" "$launcher")" = agy-ok
      test ! -e "$offHome/config/AGENTS.md" && test ! -L "$offHome/config/AGENTS.md"

      test "$(GEMINI_HOME="$userLinkHome" "$launcher")" = agy-ok
      test "$(readlink "$userLinkHome/config/AGENTS.md")" = "$userAgents"
    done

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

    minimalHome="$TMPDIR/minimal-home"
    mkdir -p "$minimalHome/.config/"{claude,codex,t3/userdata,t3-desktop/userdata}
    printf '%s\n' '{"env":{"ANTHROPIC_AUTH_TOKEN":"old","ANTHROPIC_API_KEY":"old"}}' > "$minimalHome/.config/claude/settings.json"
    printf '%s\n' '[model_providers.cliproxy]' 'experimental_bearer_token="old"' > "$minimalHome/.config/codex/config.toml"
    for t3 in t3 t3-desktop; do
      printf '%s\n' '{mine: true, providerInstances: {codex: {enabled: false}}}' > "$minimalHome/.config/$t3/userdata/settings.json"
    done
    chmod 600 "$minimalHome/.config/"{claude/settings.json,codex/config.toml,t3/userdata/settings.json,t3-desktop/userdata/settings.json}
    for script in ${
      lib.concatMapStringsSep " " minimalActivation [
        "claudeSettings"
        "codexSettings"
        "t3codeSettings"
        "t3codeDesktopSettings"
      ]
    }; do
      sed "s|/home/test|$minimalHome|g" "$script" > activate.sh
      bash activate.sh
    done
    jq -e '.env == {"ANTHROPIC_BASE_URL": "${minimal.proxy.url}"}' "$minimalHome/.config/claude/settings.json"
    jaq --from toml -e '.model_provider == "cliproxy" and .model_providers.cliproxy.experimental_bearer_token == null
      and .model_providers.cliproxy.env_key == "CLIPROXY_API_KEY"' "$minimalHome/.config/codex/config.toml"
    for t3 in t3 t3-desktop; do
      jq -e '.mine and .providerInstances.codex.enabled and .providerInstances.claudeAgent.enabled
        and (.providerInstances.pi.enabled | not) and (.providerInstances.antigravity.enabled | not)' \
        "$minimalHome/.config/$t3/userdata/settings.json"
    done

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
      and .mcp_servers.hindsight.env_vars == ["HINDSIGHT_API_TOKEN", "HINDSIGHT_DISABLED"]' "$memoryHome/.config/codex/config.toml"

    # Every Hindsight entry point reads the config of its own generation, not ~/.hindsight.
    configFile=${memoryHm.home.file.".hindsight/coding-agent.json".source}
    jq -e --arg c "$configFile" '.mcpServers.hindsight.env.HINDSIGHT_CONFIG == $c' "$memoryHome/.config/claude/.claude.json"
    jaq --from toml -e --arg c "$configFile" '.mcp_servers.hindsight.env.HINDSIGHT_CONFIG == $c' "$memoryHome/.config/codex/config.toml"
    jaq --from toml -e --arg c "$configFile" '[.hooks[][].hooks[].command | select(contains("hindsight"))]
      | length == 3 and all(contains("HINDSIGHT_CONFIG=" + $c + " exec"))' ${memoryCodexSystem}
    for hook in ${
      lib.escapeShellArgs (
        lib.concatMap (entries: map (entry: entry.command) entries) (
          lib.attrValues memory.config.modules.dev.llms.antigravity.hooks.hindsight
        )
      )
    }; do
      grep -qF "HINDSIGHT_CONFIG=$configFile exec" "$hook"
    done

    # With ~/.hindsight missing, as after a reboot before Home Manager activates, a session in a
    # repository still uses the main bank and starts no seed.
    bareHome="$TMPDIR/bare-home"
    repo="$TMPDIR/some-repo"
    mkdir -p "$bareHome"
    git init -q "$repo"
    git -C "$repo" -c user.name=t -c user.email=t@t commit -q --allow-empty -m one
    python3 ${./hindsight-recorder.py} 18765 "$TMPDIR/requests" &
    recorder=$!
    for _ in $(seq 50); do [ -e "$TMPDIR/requests" ] && break; sleep 0.1; done
    printf '{"session_id":"s1","cwd":"%s","hook_event_name":"SessionStart","source":"startup"}' "$repo" \
      | (cd "$repo" && HOME="$bareHome" HINDSIGHT_API_TOKEN=fixture sh -c ${lib.escapeShellArg (lib.head (lib.head memoryLoopback.config.modules.dev.llms.claude.settings.hooks.SessionStart).hooks).command}) > /dev/null
    sleep 2
    kill "$recorder"
    test ! -e "$bareHome/.hindsight/coding-agent.json"
    grep -q /banks/main/ "$TMPDIR/requests"
    if grep -v -e '^ready$' -e /banks/main/ "$TMPDIR/requests"; then exit 1; fi
    if grep -h seed_started "$bareHome"/.hindsight/coding-agents-logs/*.jsonl; then exit 1; fi

    jq -e '.apiUrl == "https://hindsight.home.test/hindsight-api" and .bankId == "main"
      and .manageBankConfig == false and .recallTagsMatch == "any_strict"
      and .retainTags == ["user:me", "project:{gitProject}"]
      and .paths["/home/test/nixcfg-private"] == {
        retainTags: ["user:me", "project:nixcfg"],
        retainMetadata: {repo: "nixcfg"},
        recallTags: ["memory_scope:general", "project:nixcfg"]
      }' \
      $configFile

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

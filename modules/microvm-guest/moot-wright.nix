{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.microvm-guest.mootWright;
  inherit (cfg) name;
  inherit (config.repo.secrets.global.domain) tailnet work;
  lanNodes = (import ../../config/moot-lan.nix).nodes;
  fronts = lib.mapAttrs (_: node: "https://${node}.${tailnet}") lanNodes;
  homeAssistant = {
    front = "${lanNodes.ha}.${tailnet}";
    sshHost = "home.int.${config.repo.secrets.global.domain.home}";
  };
  vm = config.modules.microvm-guest.mootVm;
  agents = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system};
  models = import ../dev/llms/models.nix;
  json = pkgs.formats.json { };
  toml = pkgs.formats.toml { };

  proxyAddress = "${vm.network.hostAddress}:${toString vm.network.proxyPort}";

  # The egress signs decrypted flows with its own CA. Node keeps its own
  # roots, so it needs the CA named on top of the system bundle.
  inherit (cfg) egressCa;
  caEnv = {
    SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
    NODE_EXTRA_CA_CERTS = "${egressCa}";
    DENO_CERT = "/etc/ssl/certs/ca-certificates.crt";
  };
  exports =
    env:
    lib.concatStringsSep "\n" (lib.mapAttrsToList (k: v: "export ${k}=${lib.escapeShellArg v}") env);

  withPlaceholder =
    bin: package: variable: extraEnv:
    pkgs.writeShellScriptBin bin ''
      ${exports ({ ${variable} = "tailnet"; } // extraEnv)}
      exec ${lib.getExe package} "$@"
    '';
  claude = withPlaceholder "claude" agents.claude-code "ANTHROPIC_AUTH_TOKEN" {
    ANTHROPIC_BASE_URL = cfg.cliproxy.url;
  };
  codex = withPlaceholder "codex" agents.codex "CLIPROXY_API_KEY" { };
  pi = agents.pi.override { useBun = false; };
  nixbotCli = pkgs.writeShellScriptBin "nixbot-cli" ''
    export PATH=${lib.makeBinPath [ pkgs.git ]}:$PATH
    export NIXBOT_URL=${fronts.ci}
    export NIXBOT_CLI_DEFAULT_FORGE=gitea
    proxy=''${HTTPS_PROXY:-http://${proxyAddress}}
    proxy=''${proxy#http://}
    exec ${lib.getExe pkgs.babashka} \
      -Dhttps.proxyHost="''${proxy%:*}" -Dhttps.proxyPort="''${proxy##*:}" \
      ${pkgs.nixbot-cli.src}/nixbot-cli "$@"
  '';
  antigravity = agents.antigravity-cli;
  t3 = pkgs.t3code.override {
    providerPackages = [
      claude
      codex
      pi
    ];
  };
  providers = [
    claude
    codex
    pi
    antigravity
  ];

  claudeSettings = {
    model = models.defaults.claude;
    includeCoAuthoredBy = false;
    # Claude Code only picks the 1h cache TTL itself on direct subscription auth.
    promptCacheTtl = "1h";
    env.ANTHROPIC_BASE_URL = cfg.cliproxy.url;
  };
  piDefaults = {
    defaultProvider = "cliproxy";
    defaultModel = models.defaults.pi;
    defaultThinkingLevel = "high";
  };
  piModels.providers.cliproxy = import ../dev/llms/cliproxy-pi-provider.nix {
    inherit (cfg.cliproxy) url;
  };
  t3Environment = ''
    .providerInstances.pi.environment = [
      ($user.providerInstances.pi.environment // [])[]
      | select(.name | IN($managed[0].providerInstances.pi.environment[].name) | not)
    ] + $managed[0].providerInstances.pi.environment
  '';

  hindsight = "${pkgs.hindsight-coding-agents}/share/hindsight-coding-agents";
  hindsightScripts = {
    SessionStart = {
      script = "sessionstart-hook";
      timeout = 30;
    };
    UserPromptSubmit = {
      script = "hook";
      timeout = 30;
    };
    Stop = {
      script = "stop-hook";
      timeout = 60;
    };
  };
  mainThread = user: "/home/${user.name}/mycroft/${user.id}/main-thread";
  hindsightHookName = script: "hindsight-claude-${script}";
  hindsightHookCommand = "\\\\A${builtins.storeDir}/[0-9a-z]{32}-(${
    lib.concatMapStringsSep "|" (hook: hindsightHookName hook.script) (lib.attrValues hindsightScripts)
  })\\\\z";
  hindsightHooks =
    user:
    lib.mapAttrs (_: hook: [
      {
        hooks = [
          {
            type = "command";
            command = "${pkgs.writeShellScript (hindsightHookName hook.script) ''
              [ "$(${lib.getExe' pkgs.coreutils "id"} -un)" = ${user.name} ] || exit 0
              case "''${T3CODE_THREAD_ID:-}" in
                "" | thread:delegated-task:*) exit 0 ;;
              esac
              [ -f ${mainThread user} ] || exit 0
              size=$(${lib.getExe' pkgs.coreutils "stat"} -c %s -- ${mainThread user} 2> /dev/null) || exit 0
              [ "$size" -le 256 ] || exit 0
              [ "$(${lib.getExe' pkgs.coreutils "tr"} -d '\000' < ${mainThread user} | ${lib.getExe' pkgs.coreutils "wc"} -c)" = "$size" ] || exit 0
              main=$(${lib.getExe' pkgs.coreutils "head"} -c 257 -- ${mainThread user} 2> /dev/null && echo .) || exit 0
              main=''${main%.}
              [ "''${#main}" -le 256 ] || exit 0
              [[ $main =~ ^[[:space:]]*([^[:space:]]+)[[:space:]]*$ ]] || exit 0
              [ "''${BASH_REMATCH[1]}" = "$T3CODE_THREAD_ID" ] || exit 0
              exec ${lib.getExe pkgs.nodejs} ${hindsight}/dist/claude-${hook.script}.js
            ''}";
            inherit (hook) timeout;
          }
        ];
      }
    ]) hindsightScripts;
  hindsightConfig =
    user:
    json.generate "coding-agent.json" {
      apiUrl = fronts.hindsight;
      apiToken = "tailnet";
      bankId = user.bank;
      dynamicBankId = false;
      retainSessions = true;
      retainTags = [ "member:${user.id}" ];
      retainContext = "conversation between family member ${user.id} and Mycroft, their personal assistant: user turns are the member's own words and decisions, assistant turns are Mycroft's";
      autoInject = "recall";
      autoInjectEveryTurns = 1;
      recallOptions = {
        types = [
          "world"
          "experience"
        ];
        budget = "low";
        max_tokens = 800;
      };
      writeTools = false;
      manageBankConfig = false;
      autoSeed = false;
      gitIngest = "none";
      codebaseSurvey = false;
      autoUpdate = false;
    };

  json5 = pkgs.python3Packages.toPythonApplication pkgs.python3Packages.json5;
  jq = lib.getExe pkgs.jq;
  remarshal = lib.getExe' pkgs.remarshal "remarshal";
  sshKeygen = lib.getExe' pkgs.openssh "ssh-keygen";
  viaProxy = "${lib.getExe' pkgs.netcat-openbsd "nc"} -X connect -x ${proxyAddress} %h %p";
  builder = cfg.nix.remoteBuilder;

  base = {
    inherit name;
    uid = 2001;
    inherit (vm.network) proxyPort;
    inherit (cfg) t3Port;
    inherit (cfg.identity) matrixId;
    homeAssistant = cfg.homeAssistant.enable;
    configService = "moot-wright-config";
    scope = "base";
    bank = null;
    mailbox = null;
    phone = false;
    phoneBackend = "bridge";
  };
  members = map (member: {
    inherit (member)
      id
      name
      uid
      proxyPort
      t3Port
      bank
      phone
      phoneBackend
      splitterPort
      phoneMcpPort
      ;
    matrixId = "@${member.name}:moot.land";
    homeAssistant = false;
    configService = "moot-wright-config-${member.name}";
    scope = "members";
    mailbox = cfg.mailboxes.${member.id} or null;
  }) cfg.members;
  wrights = [ base ] ++ members;
  mailMembers = lib.filter (user: user.mailbox != null) members;
  phoneMembers = lib.filter (user: user.phone) members;
  bridgeMembers = lib.filter (user: user.phoneBackend == "bridge") phoneMembers;
  mycroftMembers = lib.filter (user: user.phoneBackend == "mycroft") phoneMembers;
  ingressPort = user: if user.phone then user.splitterPort else user.t3Port;
  memberPorts = [
    base.t3Port
  ]
  ++ lib.concatMap (user: [
    user.t3Port
    user.splitterPort
    user.phoneMcpPort
  ]) members;
  clashingPorts = lib.filter (port: lib.count (p: p == port) memberPorts > 1) (
    lib.unique memberPorts
  );

  splitterUnit = user: "phone-splitter-${user.id}";
  bridgeUnit = user: "phone-bridge-${user.id}";
  bridgeState = user: "/home/${user.name}/.local/state/t3-dots-bridge";
  bridgeSocket = user: "/run/user/${toString user.uid}/${bridgeUnit user}/dots.sock";
  phoneToken = user: "${bridgeState user}/phone-token";
  mycroftUnit = user: "mycroft-server-${user.id}";
  mycroftState = user: "/home/${user.name}/.local/state/mycroft-server";
  mycroftSocket = user: "/run/${mycroftUnit user}/phone.sock";
  mycroftToken = user: "${mycroftState user}/phone-token";
  mycroftPublicUrl = user: "https://${user.name}.${tailnet}/mycroft";
  splitterConfig =
    user:
    pkgs.writeText "${splitterUnit user}.caddyfile" (
      if user.phoneBackend == "mycroft" then
        ''
          {
            admin off
            persist_config off
            auto_https off
            servers {
              trusted_proxies static ${vm.network.hostAddress}/32
            }
          }

          http://:${toString user.splitterPort} {
            bind fd/3
            handle /mycroft/* {
              request_body {
                max_size 50MiB
              }
              reverse_proxy unix/${mycroftSocket user}
            }
            handle {
              reverse_proxy ${vm.network.guestAddress}:${toString user.t3Port}
            }
          }
        ''
      else
        ''
          {
            admin off
            persist_config off
            auto_https off
            servers {
              trusted_proxies static ${vm.network.hostAddress}/32
            }
          }

          http://:${toString user.splitterPort} {
            bind fd/3
            handle /dots/* {
              reverse_proxy unix/${bridgeSocket user}
            }
            handle {
              reverse_proxy ${vm.network.guestAddress}:${toString user.t3Port}
            }
          }
        ''
    );
  mycroftPrepare =
    user:
    let
      state = mycroftState user;
      token = mycroftToken user;
    in
    pkgs.writeShellScript "${mycroftUnit user}-prepare" ''
      set -euo pipefail
      umask 077
      install -d -m 0700 ${state}
      if [ ! -s ${token} ]; then
        od -A n -v -t x1 -N 32 /dev/urandom | tr -d ' \n' > ${token}.new
        mv ${token}.new ${token}
      fi
    '';
  bridgeStart =
    user:
    let
      state = bridgeState user;
      token = phoneToken user;
    in
    pkgs.writeShellScript (bridgeUnit user) ''
      set -euo pipefail
      umask 077
      main=$(head -c 257 -- ${mainThread user})
      if [ "''${#main}" -gt 256 ] || ! [[ $main =~ ^[[:space:]]*([A-Za-z0-9._:-]+)[[:space:]]*$ ]]; then
        echo "${mainThread user} holds no thread id" >&2
        exit 1
      fi
      thread=''${BASH_REMATCH[1]}
      install -d -m 0700 ${state}
      if [ ! -s ${token} ]; then
        od -A n -v -t x1 -N 32 /dev/urandom | tr -d ' \n' > ${token}.new
        mv ${token}.new ${token}
      fi
      cat > "$RUNTIME_DIRECTORY/config.edn" <<EOF
      {:listen {:socket "${bridgeSocket user}"}
       :phone-token-file "${token}"
       :state-dir "${state}"
       :agent-name "Mycroft"
       :agent-mcp {:port ${toString user.phoneMcpPort}}
       :t3 {:url "http://${vm.network.guestAddress}:${toString user.t3Port}" :bin "${lib.getExe' t3 "t3"}"}
       :chats {"owner" {:thread-id "$thread"}}}
      EOF
      exec ${lib.getExe cfg.phone.package} "$RUNTIME_DIRECTORY/config.edn"
    '';

  mailStore =
    user:
    let
      identity = builtins.toJSON { inherit (user.mailbox) address imap smtp; };
    in
    "/home/${user.name}/mail/${user.mailbox.address}-${
      lib.substring 0 8 (builtins.hashString "sha256" identity)
    }";
  mailSyncUnit = user: "neverest-sync-${user.id}";
  mailPlaceholder =
    user: "TS_EGRESS_PLACEHOLDER_MAIL_${lib.toUpper (lib.replaceStrings [ "-" ] [ "_" ] user.id)}";
  mailLogin = user: {
    sasl.plain = {
      username = if user.mailbox.login != null then user.mailbox.login else user.mailbox.address;
      password.raw = mailPlaceholder user;
    };
  };
  neverestConfig =
    user:
    toml.generate "neverest.toml" {
      accounts.${user.id} = {
        store.root = mailStore user;
        proxy.url = "http://${vm.network.hostAddress}:${toString user.proxyPort}";
        tls.cert = "${egressCa}";
        imap = {
          server = "imaps://${user.mailbox.imap.host}:${toString user.mailbox.imap.port}";
        }
        // mailLogin user;
        smtp = {
          server = "smtps://${user.mailbox.smtp.host}:${toString user.mailbox.smtp.port}";
        }
        // mailLogin user;
      }
      // lib.optionalAttrs (user.mailbox.since != null) { mail.filter.since = user.mailbox.since; };
    };
  himalayaConfig =
    user:
    toml.generate "himalaya.toml" {
      accounts.${user.id} = {
        default = true;
        email = user.mailbox.address;
        pimdir.root = mailStore user;
        message.send.save-copy = true;
      };
    };

  envFile = user: "moot-wright/${user}.env";

  wright =
    user:
    let
      inherit (user) name uid;
      home = "/home/${name}";
      configHome = "${home}/.config";
      pluginsStateDir = "${home}/.local/share/ol-plugins-sync";
      t3Home = "${home}/.t3";
      dirs = {
        claude = "${configHome}/claude";
        codex = "${configHome}/codex";
        pi = "${configHome}/pi/agent";
        piT3 = "${configHome}/pi-t3/agent";
      };
      configUnit = "${user.configService}.service";

      mcpServers =
        lib.mapAttrs (_: server: removeAttrs server [ "scope" ]) (
          lib.filterAttrs (
            _: server:
            lib.elem server.scope [
              "all"
              user.scope
            ]
          ) cfg.mcpServers
        )
        // lib.optionalAttrs user.phone {
          phone =
            if user.phoneBackend == "mycroft" then
              {
                command = lib.getExe cfg.phone.mycroft.mcpPackage;
                args = [
                  "--port"
                  (toString user.phoneMcpPort)
                ];
                description = "Your person's phone, in the Mycroft app: send them a file, where an audio file arrives as a voice note, render an HTML page, suggest replies, or react to the last message they sent. Only the main Mycroft thread can use it.";
              }
            else
              {
                command = lib.getExe cfg.phone.package;
                args = [
                  "mcp"
                  "--port"
                  (toString user.phoneMcpPort)
                ];
                description = "Your person's phone, in the Dots app: send them a file, where an audio file arrives as a voice note, or react to the last message they sent. Only the main Mycroft thread can use it.";
              };
        };
      env =
        vm.proxyEnvFor user.proxyPort
        // caEnv
        // lib.genAttrs cfg.credentials (n: "TS_EGRESS_PLACEHOLDER_${n}")
        // lib.optionalAttrs user.homeAssistant { HASS_SERVER = fronts.ha; }
        // lib.optionalAttrs (user.scope == "members") {
          SWAMP_SERVE_URL = fronts.swamp;
          SWAMP_API_KEY = "TS_EGRESS_PLACEHOLDER_SWAMP_API_KEY";
          SWAMP_NO_TELEMETRY = "1";
          SWAMP_NO_INBOX_NOTICE = "1";
          SWAMP_NO_UPDATE_CHECK = "1";
        }
        // lib.optionalAttrs (user.phone && user.phoneBackend == "mycroft") {
          MYCROFT_PHONE_TOKEN_FILE = mycroftToken user;
          MYCROFT_PUBLIC_URL = mycroftPublicUrl user;
        }
        // {
          NODE_USE_ENV_PROXY = "1";
          XDG_RUNTIME_DIR = "/run/user/${toString uid}";
          DBUS_SESSION_BUS_ADDRESS = "unix:path=/run/user/${toString uid}/bus";
          MOOT_MATRIX_ID = user.matrixId;
          CLAUDE_CONFIG_DIR = dirs.claude;
          CODEX_HOME = dirs.codex;
          PI_CODING_AGENT_DIR = dirs.pi;
          T3CODE_HOME = t3Home;
          CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC = "1";
          DISABLE_AUTOUPDATER = "1";
          DISABLE_TELEMETRY = "1";
          T3CODE_TELEMETRY_ENABLED = "false";
          DO_NOT_TRACK = "1";
        };

      claudeState.mcpServers = lib.mapAttrs (
        _: server:
        if server ? command then
          {
            type = "stdio";
            inherit (server) command args;
          }
        else
          {
            type = "http";
            inherit (server) url;
          }
      ) mcpServers;
      codexSettings = {
        model = models.defaults.codex;
        model_provider = "cliproxy";
        model_providers.cliproxy = {
          name = "CLIProxyAPI";
          base_url = "${cfg.cliproxy.url}/v1";
          wire_api = "responses";
          requires_openai_auth = false;
          env_key = "CLIPROXY_API_KEY";
        };
        mcp_servers = lib.mapAttrs (_: server: removeAttrs server [ "description" ]) mcpServers;
      }
      // lib.optionalAttrs (user.scope == "members") { features.code_mode = true; };
      piPackages = profile: {
        packages = [
          "${pluginsStateDir}/profiles/${profile}"
          "${pkgs.pi-mcp-adapter}"
        ];
      };
      piMcp.mcpServers = mcpServers;
      t3Settings = {
        linkedEnvironmentsEnabled = true;
        enableProviderUpdateChecks = false;
        providerInstances = {
          claudeAgent = {
            driver = "claudeAgent";
            config.homePath = dirs.claude;
          };
          codex = {
            driver = "codex";
            config.homePath = dirs.codex;
          };
          pi = {
            driver = "pi";
            environment = [
              {
                name = "PI_CODING_AGENT_DIR";
                value = dirs.piT3;
                sensitive = false;
              }
            ];
          };
          antigravity = {
            driver = "antigravity";
            config.binaryPath = lib.getExe antigravity;
          };
        };
      };
      t3Defaults.providerInstances =
        lib.mapAttrs (_: _: { enabled = true; }) t3Settings.providerInstances
        // {
          pi = {
            displayName = "Pi";
            enabled = true;
          };
        };
      clojureConfig = pkgs.replaceVars ../dev/clojure/configs/deps.edn {
        cacheDirectory = "${home}/.cache";
      };
      pluginsSyncConfig = pkgs.writeText "ol-plugins-sync.edn" ''
        {:state-dir ${builtins.toJSON pluginsStateDir}
         :t3-settings ${builtins.toJSON "${t3Home}/userdata/settings.json"}
         :discover-t3 true
         :include-antigravity-global true
         :codex-bin ${builtins.toJSON (lib.getExe agents.codex)}
         :retain-revs 2
         :peers []
         :packs {"harness-plugins" {:url ${builtins.toJSON "${fronts.git}/ramblurr/skills.git"} :branch "main"}}
         :defaults {:plugins ["my@harness-plugins" "pstack@harness-plugins" "tstack@harness-plugins"]}
         :profiles {"pi-cli" {:harness :pi :dir ${builtins.toJSON dirs.pi}}}}
      '';

      rel = lib.removePrefix "${home}/";
      ownMcp =
        key:
        "del(.${key}.household) | if $managed[0].${key}.phone then .${key}.phone = $managed[0].${key}.phone else . end";
      mergeJson =
        absolute:
        {
          managed,
          defaults ? { },
          filter ? ".",
        }:
        let
          path = rel absolute;
        in
        ''
          install -d -m 0700 "$(dirname ${path})"
          [ -s ${path} ] || echo '{}' > ${path}
          ${lib.getExe json5} --as-json < ${path} \
            | ${jq} \
              --slurpfile defaults ${json.generate "defaults.json" defaults} \
              --slurpfile managed ${json.generate "managed.json" managed} \
              ${lib.escapeShellArg "($defaults[0] * .) as $user | $user * $managed[0] | ${filter}"} > ${path}.new
          mv ${path}.new ${path}
        '';
      mergeToml =
        absolute: settings:
        let
          path = rel absolute;
        in
        ''
          install -d -m 0700 "$(dirname ${path})"
          [ -s ${path} ] || : > ${path}
          ${remarshal} -if toml -of json < ${path} \
            | ${jq} --slurpfile managed ${json.generate "config.json" settings} ${lib.escapeShellArg ". * $managed[0] | ${ownMcp "mcp_servers"}"} \
            | ${remarshal} -if json -of toml > ${path}.new
          mv ${path}.new ${path}
        '';
      writeConfig = absolute: file: ''
        install -D -m 0644 ${file} ${rel absolute}
      '';
      configure = pkgs.writeShellScript "moot-wright-config" ''
        set -euo pipefail
        umask 077
        cd ${home}
        ${mergeJson "${dirs.claude}/settings.json" {
          managed = claudeSettings // lib.optionalAttrs (user.bank != null) { hooks = hindsightHooks user; };
          filter =
            "del(.env.ANTHROPIC_AUTH_TOKEN, .env.ANTHROPIC_API_KEY)"
            + lib.optionalString (user.bank != null) ''
              | def managed: (.command // "") | test("${hindsightHookCommand}");
                .hooks = reduce ($managed[0].hooks | to_entries[]) as $event (
                  ($user.hooks // {})
                  | map_values(map(
                      if any(.hooks[]?; managed)
                      then .hooks |= map(select(managed | not)) | select(.hooks != [])
                      else .
                      end
                    ));
                  .[$event.key] += $event.value
                )
            '';
        }}
        ${mergeJson "${dirs.claude}/.claude.json" {
          managed = claudeState;
          filter = ownMcp "mcpServers";
        }}
        ${mergeToml "${dirs.codex}/config.toml" codexSettings}
        ${mergeJson "${t3Home}/userdata/settings.json" {
          managed = t3Settings;
          defaults = t3Defaults;
          filter = t3Environment;
        }}
        ${lib.concatMapStrings
          (
            { dir, profile }:
            mergeJson "${dir}/settings.json" {
              managed = piPackages profile;
              defaults = piDefaults;
            }
            + mergeJson "${dir}/models.json" {
              managed = piModels;
              filter = ".providers.cliproxy = $managed[0].providers.cliproxy";
            }
            + mergeJson "${dir}/mcp.json" {
              managed = piMcp;
              filter = ownMcp "mcpServers";
            }
          )
          [
            {
              dir = dirs.pi;
              profile = "pi-cli";
            }
            {
              dir = dirs.piT3;
              profile = "pi";
            }
          ]
        }
        ${
          writeConfig "${configHome}/ol-plugins-sync/config.edn" pluginsSyncConfig
          + writeConfig "${home}/.clojure/deps.edn" clojureConfig
          + lib.optionalString (user.bank != null) (
            writeConfig "${home}/.hindsight/coding-agent.json" (hindsightConfig user)
          )
          + lib.optionalString (user.mailbox != null) (
            writeConfig "${configHome}/neverest/config.toml" (neverestConfig user)
            + writeConfig "${configHome}/himalaya/config.toml" (himalayaConfig user)
          )
        }
        ${lib.optionalString user.homeAssistant ''
          install -d -m 0700 .ssh
          if [ ! -s .ssh/id_ed25519 ]; then
            rm -f .ssh/id_ed25519 .ssh/id_ed25519.pub
            ${sshKeygen} -q -t ed25519 -N "" -C ${name} -f .ssh/id_ed25519
          fi
          [ -s .ssh/id_ed25519.pub ] || ${sshKeygen} -y -f .ssh/id_ed25519 > .ssh/id_ed25519.pub
        ''}
      '';
    in
    {
      environment.extraInit = ''
        if [ "$(id -u)" = ${toString uid} ]; then
        ${exports env}
        fi
      '';
      environment.etc.${envFile name}.text = lib.concatStrings (
        lib.mapAttrsToList (k: v: "${k}=${lib.escapeShellArg v}\n") env
      );

      users = {
        groups.${name}.gid = uid;
        users.${name} = {
          isNormalUser = true;
          inherit uid home;
          group = name;
          createHome = true;
          linger = true;
        };
      };
      systemd.tmpfiles.rules = [ "d ${home} 0700 ${name} ${name} -" ];

      systemd.services = {
        ${user.configService} = {
          description = "Merge managed agent settings for ${name}";
          wantedBy = [ "multi-user.target" ];
          after = [ "systemd-tmpfiles-setup.service" ];
          unitConfig.RequiresMountsFor = [ home ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            User = name;
            Group = name;
            ExecStart = configure;
          };
        };

        "user@${toString uid}" = {
          overrideStrategy = "asDropin";
          wants = [ configUnit ];
          after = [ configUnit ];
        };

        "t3-${name}" = {
          description = "T3 Code server for ${name}";
          wantedBy = [ "multi-user.target" ];
          wants = [
            "network-online.target"
            "user@${toString uid}.service"
          ];
          after = [
            "network-online.target"
            "user@${toString uid}.service"
          ];
          path =
            providers
            ++ [
              t3
              pkgs.git
              pkgs.bash
            ]
            ++ lib.optional (user.scope == "members") agents.swamp;
          environment = env // {
            HOME = home;
          };
          serviceConfig = {
            User = name;
            Group = name;
            WorkingDirectory = home;
            ExecStart = "${lib.getExe' t3 "t3"} serve --host ${vm.network.guestAddress} --port ${toString user.t3Port} ${home}";
            Restart = "on-failure";
            RestartSec = 5;
          };
        };
      };
    };

  memberFirewall = lib.concatLines (
    [
      "chain output {"
      "  type filter hook output priority filter; policy accept;"
    ]
    ++ map (
      user:
      "  oifname \"lo\" tcp dport ${toString user.t3Port} meta skuid != ${toString user.uid} counter reject"
    ) wrights
    ++ map (
      user:
      "  oifname \"lo\" tcp dport { ${
          lib.concatMapStringsSep ", " toString [
            user.splitterPort
            user.phoneMcpPort
          ]
        } } meta skuid != ${toString user.uid} counter reject"
    ) phoneMembers
    ++ map (
      user:
      "  ip daddr ${vm.network.hostAddress} tcp dport ${toString user.proxyPort} meta skuid != ${toString user.uid} counter reject"
    ) members
    ++ map (user: "  meta skuid ${toString user.uid} jump ${user.name}") members
    ++ [ "}" ]
    ++ lib.concatMap (user: [
      "chain ${user.name} {"
      "  ct direction reply accept"
      "  oifname \"lo\" accept"
      "  ip daddr ${vm.network.hostAddress} tcp dport ${toString user.proxyPort} accept"
      "  counter reject"
      "}"
    ]) members
  );
in
{
  options.modules.microvm-guest.mootWright = {
    enable = lib.mkEnableOption "a confined Moot wright: one agent user whose traffic leaves only through its own tailnet node";

    name = lib.mkOption {
      type = lib.types.strMatching "[a-z][a-z0-9-]{0,15}";
      default = config.networking.hostName;
      defaultText = lib.literalExpression "config.networking.hostName";
      description = "The wright's name: its Unix user and identity.";
    };

    t3Port = lib.mkOption {
      type = lib.types.port;
      default = 3780;
      description = "Port T3 listens on at the guest address, the target of the node's tailnet HTTPS.";
    };

    members = lib.mkOption {
      default = [ ];
      description = ''
        Member wrights: one per family member, each a Unix user with its own
        T3 server, reaching the tailnet only through its own member node on
        the host. The records come from config/moot-members.nix, which the
        host's node records read too. Members may not use the Nix daemon:
        its fixed-output builders share the guest's network under build
        uids, outside the members' firewall rules.
      '';
      type = lib.types.listOf (
        lib.types.submodule {
          options = {
            id = lib.mkOption {
              type = lib.types.strMatching "[a-z][a-z0-9-]*";
              description = "Member id, the key of its member node on the host.";
            };
            name = lib.mkOption {
              type = lib.types.strMatching "[a-z][a-z0-9-]{0,31}";
              description = "Unix user and group, and the member node's tailnet hostname.";
            };
            uid = lib.mkOption {
              type = lib.types.ints.between 1000 59999;
              description = "Unix uid and gid.";
            };
            proxyPort = lib.mkOption {
              type = lib.types.port;
              description = "Port of the member node's HTTP proxy on the tap host; the member's only way out.";
            };
            t3Port = lib.mkOption {
              type = lib.types.port;
              description = "Port the member's T3 listens on at the guest address.";
            };
            phone = lib.mkOption {
              type = lib.types.bool;
              default = false;
              description = ''
                Whether the member's phone reaches Mycroft through the member's
                splitter. When `phoneBackend` is `"bridge"`, `/dots/` goes to
                t3-dots-bridge (started once `~/mycroft/<id>/main-thread`
                exists); when `"mycroft"`, `/mycroft/` goes to mycroft-server.
                The rest goes to T3.
              '';
            };
            phoneBackend = lib.mkOption {
              type = lib.types.enum [
                "bridge"
                "mycroft"
              ];
              default = "bridge";
              description = ''
                Phone backend for a member with `phone` enabled: `"bridge"`
                runs t3-dots-bridge behind `/dots/`, and `"mycroft"` runs
                mycroft-server behind `/mycroft/` with mycroft-mcp registered
                as `phone`.

                To switch a member from `"bridge"` to `"mycroft"`:
                1. As the member, stop the bridge:
                   `systemctl --user stop phone-bridge-<id>.path phone-bridge-<id>.service`
                2. Switch the guest configuration; this updates and restarts `phone-splitter-<id>.service` and starts `mycroft-server-<id>.service`.
                3. As the member, pair the app:
                   `mycroft-server pair`
              '';
            };
            splitterPort = lib.mkOption {
              type = lib.types.port;
              description = "Port the member's splitter listens on at the guest address, the member node's target when `phone` is on.";
            };
            phoneMcpPort = lib.mkOption {
              type = lib.types.port;
              description = "Loopback port of the phone backend's agent MCP server, registered as `phone` in the member's harnesses.";
            };
            bank = lib.mkOption {
              type = lib.types.strMatching "[a-z][a-z0-9-]*";
              description = ''
                Hindsight bank that the member's main Mycroft thread in Claude Code
                retains into and recalls from, through the moot-hindsight front.
                The hooks run only when T3CODE_THREAD_ID equals the id in
                ~/mycroft/<id>/main-thread; every other turn, Codex, a
                delegated or scheduled thread, another project, or a thread
                that cannot be identified, neither recalls nor retains.
              '';
            };
          };
        }
      );
    };

    mailboxes = lib.mkOption {
      default = { };
      description = ''
        Mailboxes of member wrights, by member id. A member with one gets
        himalaya and Neverest, their config, and a user timer that runs
        `neverest sync` every 5 minutes once the member has run
        `neverest init`. Neverest logs in through the member's node proxy
        with the password TS_EGRESS_PLACEHOLDER_MAIL_<ID>, which ward's
        egress replaces with the real one. The store lives in a directory
        named for the address and servers: changing them starts a new store
        that needs its own `neverest init`, and the timer leaves the old
        one, kept for recovery, alone.
      '';
      type = lib.types.attrsOf (
        lib.types.submodule {
          options = {
            address = lib.mkOption {
              type = lib.types.str;
              description = "Mail address the member's mail is sent from and read for.";
            };
            login = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
              description = "IMAP and SMTP login, such as a provider identity's username; null uses the address.";
            };
            since = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
              example = "365d";
              description = "Oldest mail Neverest syncs, as a duration, a date or an RFC 3339 instant; null syncs all of it.";
            };
            imap = {
              host = lib.mkOption {
                type = lib.types.str;
                description = "IMAP host, implicit TLS.";
              };
              port = lib.mkOption {
                type = lib.types.port;
                default = 993;
                description = "IMAP port.";
              };
            };
            smtp = {
              host = lib.mkOption {
                type = lib.types.str;
                description = "SMTP submission host, implicit TLS.";
              };
              port = lib.mkOption {
                type = lib.types.port;
                default = 465;
                description = "SMTP submission port.";
              };
            };
          };
        }
      );
    };

    phone = {
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.t3-dots-bridge or null;
        defaultText = lib.literalExpression "pkgs.t3-dots-bridge or null";
        description = "The Dots phone bridge that members with `phone` and `phoneBackend = \"bridge\"` run, t3-dots-bridge.";
      };
      mycroft = {
        serverPackage = lib.mkOption {
          type = lib.types.nullOr lib.types.package;
          default = pkgs.mycroft-server or null;
          defaultText = lib.literalExpression "pkgs.mycroft-server or null";
          description = "The Mycroft server that members with `phone` and `phoneBackend = \"mycroft\"` run, mycroft-server. Its system unit gets `MISTRAL_API_KEY=TS_EGRESS_PLACEHOLDER_MISTRAL_API_KEY`, `MYCROFT_STT_PROVIDERS=mistral`, and `MYCROFT_STT_CA_BUNDLE_FILE` pointing at the guest's CA bundle for ward's Mistral realtime transcription egress.";
        };
        mcpPackage = lib.mkOption {
          type = lib.types.nullOr lib.types.package;
          default = pkgs.mycroft-mcp or null;
          defaultText = lib.literalExpression "pkgs.mycroft-mcp or null";
          description = "The stdio MCP shim that members with `phone` and `phoneBackend = \"mycroft\"` register as `phone`, mycroft-mcp.";
        };
      };
    };

    egressCa = lib.mkOption {
      type = lib.types.path;
      default = ../../config/ts-egress-ca.pem;
      description = ''
        CA certificate ward's egress signs the flows it decrypts with. Node
        and Neverest trust it on top of the system bundle.
      '';
    };

    cliproxy.url = lib.mkOption {
      type = lib.types.str;
      apply = lib.removeSuffix "/";
      default = "https://moot-llm.${tailnet}";
      defaultText = lib.literalExpression ''"https://moot-llm.''${tailnet}"'';
      description = "CLIProxyAPI root URL, without /v1. It knows the wright by its tailnet identity.";
    };

    nix = {
      maxJobs = lib.mkOption {
        type = lib.types.ints.unsigned;
        default = if cfg.nix.remoteBuilder == null then lib.max 1 (config.microvm.vcpu / 2) else 0;
        defaultText = lib.literalExpression "if remoteBuilder == null then max 1 (microvm.vcpu / 2) else 0";
        description = "Local build jobs; 0 builds only on the remote builder.";
      };
      remoteBuilder = lib.mkOption {
        default = null;
        description = ''
          Remote builder reached over ssh-ng through the node's proxy. The
          builder's node knows the guest by its tailnet identity, so the guest
          holds no SSH key. Without one, the guest builds locally.
        '';
        type = lib.types.nullOr (
          lib.types.submodule {
            options = {
              hostName = lib.mkOption {
                type = lib.types.str;
                description = "Builder hostname; tailnet names resolve through the node's proxy.";
              };
              publicHostKey = lib.mkOption {
                type = lib.types.str;
                description = "The SSH host key of the builder's node, as an OpenSSH public key line.";
              };
              systems = lib.mkOption {
                type = lib.types.listOf lib.types.str;
                default = [ pkgs.stdenv.hostPlatform.system ];
                defaultText = lib.literalExpression "[ pkgs.stdenv.hostPlatform.system ]";
                description = "Systems the builder builds for.";
              };
              maxJobs = lib.mkOption {
                type = lib.types.ints.positive;
                default = 4;
                description = "Concurrent builds on the builder.";
              };
              speedFactor = lib.mkOption {
                type = lib.types.ints.positive;
                default = 1;
                description = "Relative builder speed.";
              };
              supportedFeatures = lib.mkOption {
                type = lib.types.listOf lib.types.str;
                default = [
                  "benchmark"
                  "big-parallel"
                ];
                description = "System features the builder supports.";
              };
            };
          }
        );
      };
    };

    identity = {
      gitName = lib.mkOption {
        type = lib.types.str;
        default = config.modules.users.primaryUser.name;
        defaultText = lib.literalExpression "config.modules.users.primaryUser.name";
        description = "Git author and committer name. Forgejo records which wright pushed.";
      };
      gitEmail = lib.mkOption {
        type = lib.types.str;
        default = config.modules.users.primaryUser.email;
        defaultText = lib.literalExpression "config.modules.users.primaryUser.email";
        description = "Git author and committer email.";
      };
      matrixId = lib.mkOption {
        type = lib.types.str;
        default = "@${name}:moot.land";
        defaultText = lib.literalExpression ''"@''${name}:moot.land"'';
        description = "Matrix ID, exported as MOOT_MATRIX_ID.";
      };
    };

    mcpServers = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule {
          options = {
            url = lib.mkOption {
              type = lib.types.str;
              description = "Streamable HTTP endpoint.";
            };
            description = lib.mkOption {
              type = lib.types.str;
              description = "What the server is for, shown to the agent where the harness supports it.";
            };
            scope = lib.mkOption {
              type = lib.types.enum [
                "all"
                "base"
                "members"
              ];
              default = "all";
              description = "Which wrights get the server: every one, only the base wright, or only the member wrights.";
            };
          };
        }
      );
      default = { };
      description = "MCP servers configured in Claude, Codex and Pi of the wrights in each server's scope, by name.";
    };

    homeAssistant = {
      enable = lib.mkEnableOption ''
        Home Assistant through the moot-ha front: its MCP server, its REST
        API with the front's token, and root SSH to its host. The wright
        holds only an SSH key, generated in its home on first start
      '';
      frontHostKey = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = ''
          The SSH host key of the moot-ha node, as an OpenSSH public key line.
          SSH to Home Assistant is configured once it is set.
        '';
      };
    };

    credentials = lib.mkOption {
      type = lib.types.listOf (lib.types.strMatching "[A-Z][A-Z0-9_]*");
      default = [ ];
      description = ''
        Credentials the egress injects for this wright. Each is exported as a
        variable of the same name holding the placeholder
        TS_EGRESS_PLACEHOLDER_<NAME>; the egress swaps in the secret.
      '';
    };

    extraPackages = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [ ];
      description = "Additional system packages for the wright.";
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        assertions = [
          {
            assertion = lib.all (id: lib.any (member: member.id == id) members) (lib.attrNames cfg.mailboxes);
            message = "modules.microvm-guest.mootWright.mailboxes names a member the wright does not have: ${lib.concatStringsSep ", " (lib.attrNames cfg.mailboxes)}";
          }
          {
            assertion = bridgeMembers == [ ] || cfg.phone.package != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) bridgeMembers
            } have the phone bridge on, but mootWright.phone.package is null.";
          }
          {
            assertion = mycroftMembers == [ ] || cfg.phone.mycroft.serverPackage != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) mycroftMembers
            } have the Mycroft server on, but mootWright.phone.mycroft.serverPackage is null.";
          }
          {
            assertion = mycroftMembers == [ ] || cfg.phone.mycroft.mcpPackage != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) mycroftMembers
            } have the Mycroft server on, but mootWright.phone.mycroft.mcpPackage is null.";
          }
          {
            assertion = clashingPorts == [ ];
            message = "modules.microvm-guest.mootWright: the wright and its members share ports: ${
              lib.concatMapStringsSep ", " toString clashingPorts
            }";
          }
        ];
        modules.motd.units = map (user: "t3-${user.name}.service") wrights;
        users = lib.mkMerge (map (user: (wright user).users) wrights);
        systemd = lib.mkMerge (map (user: (wright user).systemd) wrights);
        environment = lib.mkMerge (map (user: (wright user).environment) wrights);
      }
      {
        modules.microvm-guest = {
          mootWright.mcpServers = {
            code-search = {
              url = "${fronts.src}/mcp/read";
              description = "Search code across the mirrored dependency repositories.";
            };
            home-assistant = lib.mkIf cfg.homeAssistant.enable {
              scope = "all";
              url = "${fronts.ha}/api/webhook/mcp_${name}";
              description = "Inspect and control Home Assistant.";
            };
          };
          mootVm = {
            enable = true;
            network.ingressPorts = map ingressPort wrights;
          };
          mounts = [
            "var/lib"
            "home"
          ];
        };

        programs.git = {
          enable = true;
          config = {
            user.name = cfg.identity.gitName;
            user.email = cfg.identity.gitEmail;
            init.defaultBranch = "main";
            url = {
              "${fronts.git}/".insteadOf = "https://git.${work}/";
              "${fronts.src}/".insteadOf = "https://src.${work}/";
            };
          };
        };

        environment.systemPackages =
          providers
          ++ [
            t3
            pkgs.harness-plugins-sync
            nixbotCli
          ]
          ++ cfg.extraPackages;
        nix = {
          settings = {
            max-jobs = cfg.nix.maxJobs;
            experimental-features = [
              "nix-command"
              "flakes"
            ];
          };
          distributedBuilds = builder != null;
          buildMachines = lib.optional (builder != null) {
            inherit (builder)
              hostName
              systems
              maxJobs
              speedFactor
              supportedFeatures
              ;
            protocol = "ssh-ng";
          };
        };
        programs.ssh = lib.mkMerge [
          (lib.mkIf (builder != null) {
            knownHosts.${builder.hostName}.publicKey = builder.publicHostKey;
            extraConfig = ''
              Host ${builder.hostName}
                ProxyCommand ${viaProxy}
            '';
          })
          (lib.mkIf (cfg.homeAssistant.enable && cfg.homeAssistant.frontHostKey != null) {
            knownHosts = {
              ${homeAssistant.front}.publicKey = cfg.homeAssistant.frontHostKey;
              ${homeAssistant.sshHost}.publicKey = lib.fileContents ../../config/ssh/home-assistant-host.pub;
            };
            extraConfig = ''
              Host ${homeAssistant.front}
                ProxyCommand ${viaProxy}
              Host ${homeAssistant.sshHost}
                User root
                ProxyCommand ${lib.getExe' config.programs.ssh.package "ssh"} -T ${homeAssistant.front}
            '';
          })
        ];

        systemd.user.services.harness-plugins-sync = {
          description = "Sync agent plugin packs and update harness bindings";
          unitConfig.ConditionPathExists = "/etc/${envFile "%u"}";
          path = [ pkgs.git ];
          serviceConfig = {
            Type = "oneshot";
            EnvironmentFile = "/etc/${envFile "%u"}";
            ExecStart = "${lib.getExe pkgs.harness-plugins-sync} sync";
          };
        };
        systemd.user.timers.harness-plugins-sync = {
          description = "Periodically sync agent plugin packs";
          wantedBy = [ "timers.target" ];
          unitConfig.ConditionPathExists = "/etc/${envFile "%u"}";
          timerConfig = {
            OnCalendar = "*:0/15";
            Persistent = true;
          };
        };
      }

      (lib.mkIf (members != [ ]) {
        users.users = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair user.name {
              packages = [
                pkgs.babashka
                agents.swamp
              ];
            }
          ) members
        );
        systemd.user.services.mycroft-sync = {
          description = "Pull the Mycroft source and sync its kernel into the member's repo";
          unitConfig = {
            ConditionUser = map (user: "|${user.name}") members;
            ConditionPathExists = "%h/mycroft/src/bin/mycroft-sync";
          };
          path = [
            pkgs.babashka
            pkgs.git
            pkgs.gnutar
          ];
          environment.MYCROFT_HOME_DOMAIN = config.repo.secrets.global.domain.home;
          serviceConfig = {
            Type = "oneshot";
            EnvironmentFile = "/etc/${envFile "%u"}";
            ExecStart = "%h/mycroft/src/bin/mycroft-sync";
          };
        };
        systemd.user.timers.mycroft-sync = {
          description = "Mycroft kernel and family repo sync every 5 minutes";
          wantedBy = [ "timers.target" ];
          unitConfig.ConditionUser = map (user: "|${user.name}") members;
          timerConfig = {
            OnCalendar = "*:0/5";
            Persistent = true;
          };
        };
        nix.settings.allowed-users = [
          "root"
          name
        ];
        systemd.services.nscd.serviceConfig.Environment = [ "NSNCD_IGNORE_HOSTS=true" ];
        networking.nftables = {
          enable = true;
          tables.moot-wright-members = {
            family = "inet";
            content = memberFirewall;
          };
        };
      })

      (lib.mkIf (phoneMembers != [ ]) {
        systemd.services = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (splitterUnit user) {
              description =
                if user.phoneBackend == "mycroft" then
                  "Send ${user.name}'s tailnet HTTPS at /mycroft/ to the Mycroft server and the rest to T3"
                else
                  "Send ${user.name}'s tailnet HTTPS at /dots/ to the phone bridge and the rest to T3";
              serviceConfig = {
                User = user.name;
                Group = user.name;
                ExecStart = "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${splitterConfig user}";
                Restart = "on-failure";
                RestartSec = 5;
              };
            }
          ) phoneMembers
        );
        systemd.sockets = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (splitterUnit user) {
              description = "Hold ${user.name}'s splitter port for the splitter";
              wantedBy = [ "sockets.target" ];
              socketConfig = {
                ListenStream = "${vm.network.guestAddress}:${toString user.splitterPort}";
                FreeBind = true;
              };
            }
          ) phoneMembers
        );
      })

      (lib.mkIf (bridgeMembers != [ ]) {
        systemd.user.services = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (bridgeUnit user) {
              description = "Dots phone bridge to ${user.name}'s main Mycroft thread";
              unitConfig.ConditionUser = user.name;
              path = [ pkgs.coreutils ];
              serviceConfig = {
                EnvironmentFile = "/etc/${envFile user.name}";
                RuntimeDirectory = bridgeUnit user;
                RuntimeDirectoryMode = "0700";
                ExecStart = bridgeStart user;
                Restart = "on-failure";
                RestartSec = 5;
              };
            }
          ) bridgeMembers
        );
        systemd.user.paths = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (bridgeUnit user) {
              description = "Start ${user.name}'s phone bridge once Mycroft records its main thread";
              wantedBy = [ "default.target" ];
              unitConfig.ConditionUser = user.name;
              pathConfig.PathExists = mainThread user;
            }
          ) bridgeMembers
        );
      })

      (lib.mkIf (mycroftMembers != [ ]) {
        users.users = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair user.name {
              packages = [ cfg.phone.mycroft.serverPackage ];
            }
          ) mycroftMembers
        );
        systemd.services = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (mycroftUnit user) {
              description = "Mycroft server for ${user.name}'s phone";
              wantedBy = [ "multi-user.target" ];
              wants = [ "network-online.target" ];
              after = [
                "network-online.target"
                "${user.configService}.service"
                "t3-${user.name}.service"
              ];
              unitConfig.RequiresMountsFor = [ "/home/${user.name}" ];
              restartTriggers = [ config.environment.etc.${envFile user.name}.source ];
              path = [ pkgs.coreutils ];
              environment = {
                MYCROFT_SOCKET = mycroftSocket user;
                MYCROFT_STATE_DIR = mycroftState user;
                MYCROFT_PHONE_TOKEN_FILE = mycroftToken user;
                MYCROFT_MAIN_THREAD_FILE = mainThread user;
                MYCROFT_AGENT_MCP_PORT = toString user.phoneMcpPort;
                MYCROFT_AGENT_NAME = "Mycroft";
                MYCROFT_PUBLIC_URL = mycroftPublicUrl user;
                MYCROFT_PUSH_SUBJECT = mycroftPublicUrl user;
                MYCROFT_T3_URL = "http://${vm.network.guestAddress}:${toString user.t3Port}";
                MYCROFT_T3_BIN = lib.getExe' t3 "t3";
                MYCROFT_TITLES_URL = cfg.cliproxy.url;
                MISTRAL_API_KEY = "TS_EGRESS_PLACEHOLDER_MISTRAL_API_KEY";
                MYCROFT_STT_PROVIDERS = "mistral";
                MYCROFT_STT_CA_BUNDLE_FILE = caEnv.SSL_CERT_FILE;
                JAVA_TOOL_OPTIONS = lib.concatStringsSep " " [
                  "-Dhttps.proxyHost=${vm.network.hostAddress}"
                  "-Dhttps.proxyPort=${toString user.proxyPort}"
                  "-Dhttp.proxyHost=${vm.network.hostAddress}"
                  "-Dhttp.proxyPort=${toString user.proxyPort}"
                  "-Dhttp.nonProxyHosts=localhost|127.0.0.1|::1|${vm.network.guestAddress}"
                ];
              };
              serviceConfig = {
                User = user.name;
                Group = user.name;
                WorkingDirectory = "/home/${user.name}";
                EnvironmentFile = "/etc/${envFile user.name}";
                RuntimeDirectory = mycroftUnit user;
                RuntimeDirectoryMode = "0700";
                ExecStartPre = mycroftPrepare user;
                ExecStart = lib.getExe cfg.phone.mycroft.serverPackage;
                Restart = "on-failure";
                RestartSec = 5;
              };
            }
          ) mycroftMembers
        );
      })

      (lib.mkIf (mailMembers != [ ]) {
        users.users = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair user.name {
              packages = [
                pkgs.himalaya
                pkgs.neverest
              ];
            }
          ) mailMembers
        );
        systemd.user.services = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (mailSyncUnit user) {
              description = "Sync ${user.mailbox.address} and send what himalaya queued";
              unitConfig = {
                ConditionUser = user.name;
                ConditionPathExists = "${mailStore user}/local/neverest.json";
              };
              serviceConfig = {
                Type = "oneshot";
                ExecStart = "${lib.getExe pkgs.neverest} sync";
                SuccessExitStatus = 3;
              };
            }
          ) mailMembers
        );
        systemd.user.timers = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (mailSyncUnit user) {
              description = "Sync ${user.mailbox.address} every 5 minutes";
              wantedBy = [ "timers.target" ];
              unitConfig.ConditionUser = user.name;
              timerConfig.OnCalendar = "*:0/5";
            }
          ) mailMembers
        );
      })
    ]
  );
}

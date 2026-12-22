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
  t3Providers = [
    claude
    codex
    pi
  ];
  t3 = pkgs.t3code.override { providerPackages = t3Providers; };
  providers = t3Providers ++ [ antigravity ];

  claudeSettings = {
    model = models.defaults.claude;
    includeCoAuthoredBy = false;
    # Claude Code only picks the 1h cache TTL itself on direct subscription auth.
    promptCacheTtl = "1h";
    env.ANTHROPIC_BASE_URL = cfg.cliproxy.url;
  };
  piDefaults = clientDefaults: {
    defaultProvider = "cliproxy";
    defaultModel = clientDefaults.pi;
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
  mainThreadGuard = user: ''
    is_main_thread() {
      [ "$(${lib.getExe' pkgs.coreutils "id"} -un)" = ${user.name} ] || return 1
      case "''${T3CODE_THREAD_ID:-}" in
        "" | thread:delegated-task:*) return 1 ;;
      esac
      [ -f ${mainThread user} ] || return 1
      size=$(${lib.getExe' pkgs.coreutils "stat"} -c %s -- ${mainThread user} 2> /dev/null) || return 1
      [ "$size" -le 256 ] || return 1
      [ "$(${lib.getExe' pkgs.coreutils "tr"} -d '\000' < ${mainThread user} | ${lib.getExe' pkgs.coreutils "wc"} -c)" = "$size" ] || return 1
      main=$(${lib.getExe' pkgs.coreutils "head"} -c 257 -- ${mainThread user} 2> /dev/null && echo .) || return 1
      main=''${main%.}
      [ "''${#main}" -le 256 ] || return 1
      [[ $main =~ ^[[:space:]]*([^[:space:]]+)[[:space:]]*$ ]] || return 1
      [ "''${BASH_REMATCH[1]}" = "$T3CODE_THREAD_ID" ] || return 1
    }
  '';
  piMemory =
    user:
    assert user.bank != "main";
    json.generate "epimetheus.jsonc" (
      import ../dev/llms/epimetheus.nix {
        apiUrl = fronts.hindsight;
        bankId = user.bank;
        tag = "member:${user.id}";
      }
      // {
        apiKey = "tailnet";
        toolsEnabled = false;
      }
    );
  t3Pi =
    user:
    pkgs.writeShellScript "pi" ''
      ${mainThreadGuard user}
      for arg in "$@"; do
        case "$arg" in
          --fork|--fork=*) exec ${lib.getExe pi} "$@" ;;
        esac
      done
      if is_main_thread; then
        export EPIMETHEUS_BANK_ID=${user.bank}
        export HINDSIGHT_API_URL=${fronts.hindsight}
        set -- --extension ${pkgs.epimetheus}/src/index.ts "$@"
      fi
      exec ${lib.getExe pi} "$@"
    '';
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
              ${mainThreadGuard user}
              is_main_thread || exit 0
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
    browser = false;
    browserViewer = false;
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
      browser
      browserViewer
      phoneBootstrap
      backgroundPromptsSha256
      splitterPort
      viewerPort
      phoneMcpPort
      ;
    matrixId = "@${member.name}:moot.land";
    homeAssistant = false;
    configService = "moot-wright-config-${member.name}";
    scope = "members";
    mailbox = cfg.mailboxes.${member.id} or null;
  }) cfg.members;
  wrights = lib.optional cfg.enableBaseWright base ++ members;
  mailMembers = lib.filter (user: user.mailbox != null) members;
  phoneMembers = lib.filter (user: user.phone) members;
  browserMembers = lib.filter (user: user.browser) members;
  viewerMembers = lib.filter (user: user.browserViewer) members;
  viewerEnabled = user: user.browserViewer && user.browser && user.phone;
  activeViewerMembers = lib.filter viewerEnabled members;
  ownerLoginsFor =
    id: lib.attrNames (lib.filterAttrs (_: memberId: memberId == id) cfg.browser.viewerOwnerLogins);
  viewerGate = config.modules.microvm-guest.mootViewerGate;
  hasBackgroundTasks = lib.any (user: user.backgroundPromptsSha256 != null) members;
  ingressPort = user: if user.phone then user.splitterPort else user.t3Port;
  memberPorts = [
    base.t3Port
  ]
  ++ lib.concatMap (user: [
    user.t3Port
    user.splitterPort
    user.viewerPort
    user.phoneMcpPort
  ]) members;
  clashingPorts = lib.filter (port: lib.count (p: p == port) memberPorts > 1) (
    lib.unique memberPorts
  );

  splitterUnit = user: "phone-splitter-${user.id}";
  mycroftUnit = user: "mycroft-server-${user.id}";
  mycroftState = user: "/home/${user.name}/.local/state/mycroft-server";
  mycroftSocket = user: "/run/${mycroftUnit user}/phone.sock";
  mycroftToken = user: "${mycroftState user}/phone-token";
  mycroftPublicUrl = user: "https://${user.name}.${tailnet}/mycroft";
  bootstrapEnv =
    user:
    lib.optionalAttrs user.phoneBootstrap {
      MYCROFT_BOOTSTRAP_PROVIDER = "pi";
      MYCROFT_BOOTSTRAP_MODEL = "cliproxy/gpt-6.3-astra";
      MYCROFT_BOOTSTRAP_MAIN_OPTIONS = "thinking=low";
      MYCROFT_BOOTSTRAP_BACKGROUND_OPTIONS = "thinking=medium";
    }
    // lib.optionalAttrs (user.backgroundPromptsSha256 != null) {
      MYCROFT_BACKGROUND_TASKS_FILE = "/run/${mycroftUnit user}/background-tasks.json";
    };
  splitterConfig =
    user:
    pkgs.writeText "${splitterUnit user}.caddyfile" ''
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
    '';
  mycroftPrepare =
    user:
    let
      state = mycroftState user;
      token = mycroftToken user;
    in
    pkgs.writeShellScript "${mycroftUnit user}-prepare" (
      ''
        set -euo pipefail
        umask 077
        install -d -m 0700 ${state}
        if [ ! -s ${token} ]; then
          od -A n -v -t x1 -N 32 /dev/urandom | tr -d ' \n' > ${token}.new
          mv ${token}.new ${token}
        fi
      ''
      + lib.optionalString (user.backgroundPromptsSha256 != null) ''
        ${lib.getExe pkgs.python3} -I ${./mycroft-background.py} \
          /home/${user.name}/mycroft/src/server/background-prompts.json \
          ${user.backgroundPromptsSha256} ${lib.escapeShellArg config.time.timeZone}
      ''
    );

  mailboxOptions = {
    address = lib.mkOption {
      type = lib.types.str;
      description = "Mail address the account's mail is sent from and read for.";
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

  mailPlaceholder =
    name: "TS_EGRESS_PLACEHOLDER_MAIL_${lib.toUpper (lib.replaceStrings [ "-" ] [ "_" ] name)}";
  mailAccounts =
    user:
    [
      {
        name = user.id;
        default = true;
        inherit (user) mailbox;
        unit = "neverest-sync-${user.id}";
        placeholder = mailPlaceholder user.id;
      }
    ]
    ++ lib.mapAttrsToList (acct: mailbox: {
      name = acct;
      default = false;
      inherit mailbox;
      unit = "neverest-sync-${user.id}-${acct}";
      placeholder = mailPlaceholder "${user.id}_${acct}";
    }) user.mailbox.extra;
  mailStore =
    user: mailbox:
    let
      identity = builtins.toJSON { inherit (mailbox) address imap smtp; };
    in
    "/home/${user.name}/mail/${mailbox.address}-${
      lib.substring 0 8 (builtins.hashString "sha256" identity)
    }";
  mailLogin = account: {
    sasl.plain = {
      username = if account.mailbox.login != null then account.mailbox.login else account.mailbox.address;
      password.raw = account.placeholder;
    };
  };
  neverestConfig =
    user:
    toml.generate "neverest.toml" {
      accounts = lib.listToAttrs (
        map (
          account:
          lib.nameValuePair account.name (
            {
              store.root = mailStore user account.mailbox;
              proxy.url = "http://${vm.network.hostAddress}:${toString user.proxyPort}";
              tls.cert = "${egressCa}";
              imap = {
                server = "imaps://${account.mailbox.imap.host}:${toString account.mailbox.imap.port}";
              }
              // mailLogin account;
              smtp = {
                server = "smtps://${account.mailbox.smtp.host}:${toString account.mailbox.smtp.port}";
              }
              // mailLogin account;
            }
            // lib.optionalAttrs (account.mailbox.since != null) { mail.filter.since = account.mailbox.since; }
          )
        ) (mailAccounts user)
      );
    };
  himalayaConfig =
    user:
    toml.generate "himalaya.toml" {
      accounts = lib.listToAttrs (
        map (
          account:
          lib.nameValuePair account.name (
            {
              email = account.mailbox.address;
              pimdir.root = mailStore user account.mailbox;
              message.send.save-copy = true;
            }
            // lib.optionalAttrs account.default { default = true; }
          )
        ) (mailAccounts user)
      );
    };

  envFile = user: "moot-wright/${user}.env";
  browserEnvFile = user: "moot-wright/${user}-browser.env";
  browserDisplayUnit = user: "mycroft-browser-display-${user.id}";
  browserDaemonUnit = user: "mycroft-browser-${user.id}";
  browserState = user: "/home/${user.name}/.local/state/mycroft-browser";
  browserRuntime = user: "/run/user/${toString user.uid}/mycroft-browser";
  browserWaylandRuntime = user: "${browserRuntime user}/wayland";
  browserWorkspace = user: "/home/${user.name}/mycroft/${user.id}/workspace";
  browserWaylandIndex = 1;
  browserWaylandDisplay = "wayland-${toString browserWaylandIndex}";
  browserDaemonEnv =
    user:
    vm.proxyEnvFor user.proxyPort
    // {
      inherit (caEnv) SSL_CERT_FILE;
      XDG_RUNTIME_DIR = browserWaylandRuntime user;
      MYCROFT_BROWSER_STATE_DIR = browserState user;
      MYCROFT_BROWSER_RUNTIME_DIR = browserRuntime user;
      MYCROFT_BROWSER_WORKSPACE_DIR = browserWorkspace user;
      WAYLAND_DISPLAY = browserWaylandDisplay;
      MOZ_ENABLE_WAYLAND = "1";
      GDK_BACKEND = "wayland";
      XDG_SESSION_TYPE = "wayland";
      CAMOUCAT_TELEMETRY = "0";
    };
  browserDisplayPrepare = pkgs.writeShellScript "mycroft-browser-display-prepare" ''
    set -euo pipefail
    umask 077
    runtime="$1"
    wayland_runtime="$2"
    ${lib.getExe' pkgs.coreutils "install"} -d -m 0700 "$runtime" "$wayland_runtime"
    ${lib.getExe' pkgs.coreutils "chmod"} 0700 "$runtime" "$wayland_runtime"
    for sock in "$runtime/selkies.sock" "$wayland_runtime/${browserWaylandDisplay}"; do
      if [ -e "$sock" ] || [ -L "$sock" ]; then
        if [ ! -S "$sock" ]; then
          echo "mycroft-browser-display: $sock exists and is not a socket" >&2
          exit 1
        fi
        ${lib.getExe' pkgs.coreutils "rm"} -f "$sock"
      fi
    done
    lock="$wayland_runtime/${browserWaylandDisplay}.lock"
    if [ -e "$lock" ] || [ -L "$lock" ]; then
      if [ ! -f "$lock" ] || [ -L "$lock" ]; then
        echo "mycroft-browser-display: $lock exists and is not a regular file" >&2
        exit 1
      fi
      ${lib.getExe' pkgs.coreutils "rm"} -f "$lock"
    fi
  '';
  browserDisplayWait = pkgs.writeShellScript "mycroft-browser-display-wait" ''
    set -euo pipefail
    runtime="$1"
    wayland_runtime="$2"
    wayland="$wayland_runtime/${browserWaylandDisplay}"
    sock="$runtime/selkies.sock"
    for _ in $(${lib.getExe' pkgs.coreutils "seq"} 150); do
      if [ -S "$wayland" ] && [ -S "$sock" ]; then
        ${lib.getExe' pkgs.coreutils "chmod"} 0600 "$wayland" "$sock"
        exit 0
      fi
      if [ -n "''${MAINPID:-}" ] && ! kill -0 "$MAINPID" 2>/dev/null; then
        echo "mycroft-browser-display: selkies exited before sockets became ready" >&2
        exit 1
      fi
      ${lib.getExe' pkgs.coreutils "sleep"} 0.2
    done
    echo "mycroft-browser-display: timed out waiting for $wayland and $sock" >&2
    exit 1
  '';
  browserDisplayCleanup = pkgs.writeShellScript "mycroft-browser-display-cleanup" ''
    set -euo pipefail
    runtime="$1"
    wayland_runtime="$2"
    if [ -S "$runtime/selkies.sock" ]; then
      ${lib.getExe' pkgs.coreutils "rm"} -f "$runtime/selkies.sock"
    fi
    if [ -d "$wayland_runtime" ] && [ ! -L "$wayland_runtime" ]; then
      ${lib.getExe' pkgs.findutils "find"} "$wayland_runtime" -maxdepth 1 -type s -delete
      lock="$wayland_runtime/${browserWaylandDisplay}.lock"
      if [ -f "$lock" ] && [ ! -L "$lock" ]; then
        ${lib.getExe' pkgs.coreutils "rm"} -f "$lock"
      fi
    fi
  '';
  browserDaemonWait = pkgs.writeShellScript "mycroft-browser-daemon-wait" ''
    set -euo pipefail
    sock="$MYCROFT_BROWSER_RUNTIME_DIR/browser.sock"
    for _ in $(${lib.getExe' pkgs.coreutils "seq"} 150); do
      if [ -S "$sock" ] && ${lib.getExe' pkgs.iproute2 "ss"} -Hxl | ${lib.getExe pkgs.gnugrep} -Fq "$sock"; then
        exit 0
      fi
      if [ -n "''${MAINPID:-}" ] && ! kill -0 "$MAINPID" 2>/dev/null; then
        echo "mycroft-browser: browser-daemon exited before $sock became ready" >&2
        exit 1
      fi
      ${lib.getExe' pkgs.coreutils "sleep"} 0.2
    done
    echo "mycroft-browser: timed out waiting for $sock" >&2
    exit 1
  '';
  browserDisplayExecStart =
    user:
    lib.concatStringsSep " " [
      (lib.getExe cfg.browser.selkiesPackage)
      "--unix-socket ${browserRuntime user}/selkies.sock"
      "--enable-basic-auth=false"
      "--mode websockets"
      "--enable-dual-mode=false"
      "--wayland=true"
      "--wayland-socket-index=${toString browserWaylandIndex}"
      "--auto-gpu=false"
      "--use-cpu=true"
      "--encoder h264enc"
      "--wm=true"
      "--desktop=false|locked"
      "--wm-maximize=true|locked"
      "--wm-decorations=false"
      "--wm-menus=false"
      "--wm-keybinds=false"
      "--session-switch=false"
      "--enable-resize=true"
      "--resize-min-short-side=560"
      "--audio-enabled=false"
      "--microphone-enabled=false"
      "--webcam-enabled=false"
      "--gamepad-enabled=false"
      "--enable-clipboard=false"
      "--command-enabled=false"
      "--file-transfers none"
      "--file-dialogs=false"
      "--printing-enabled=false"
      "--enable-sharing=false"
      "--pelorus=false"
      "--enable-metrics-http=false"
      "--frame-ancestors \"'none'\""
    ];

  instructionParts =
    { extraText, extraFiles, ... }:
    lib.filter (s: s != "") ([ extraText ] ++ map builtins.readFile extraFiles);
  sharedInstructions = instructionParts cfg.instructions;
  renderInstructions =
    label: parts:
    lib.optionalString (parts != [ ]) (
      lib.removeSuffix "\n" (
        lib.concatStringsSep "\n\n" (
          [ "# ${label} Defaults\n\nThese instructions apply to every ${label} session for this user." ]
          ++ parts
        )
      )
      + "\n"
    );
  instructions = {
    claude = renderInstructions "Claude" sharedInstructions;
    codex = renderInstructions "Codex" sharedInstructions;
    pi = renderInstructions "Pi" sharedInstructions;
    antigravity = renderInstructions "Antigravity" (
      sharedInstructions ++ instructionParts cfg.instructions.antigravity
    );
  };
  antigravityAgents = pkgs.writeText "antigravity-AGENTS.md" instructions.antigravity;
  instructedAntigravity = pkgs.writeShellScriptBin "agy" ''
    if [ -n "''${GEMINI_HOME:-}" ]; then
      agents="$GEMINI_HOME/config/AGENTS.md"
      case "$(${lib.getExe' pkgs.coreutils "readlink"} "$agents" 2>/dev/null || true)" in
        ${builtins.storeDir}/*-antigravity-AGENTS.md)
          ln -sfn ${antigravityAgents} "$agents"
          ;;
        *)
          if [ ! -e "$agents" ] && [ ! -L "$agents" ]; then
            mkdir -p "$GEMINI_HOME/config"
            ln -sfn ${antigravityAgents} "$agents"
          else
            echo "agy: $agents is not a link to the Nix instructions, so they were not installed" >&2
          fi
          ;;
      esac
    fi
    exec ${lib.getExe antigravity} "$@"
  '';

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
      clientDefaults = if user.scope == "members" then models.memberDefaults else models.defaults;
      instructed = user.scope == "base";
      instructionFiles = lib.filterAttrs (_: text: instructed && text != "") {
        "${dirs.claude}/CLAUDE.md" = instructions.claude;
        "${dirs.codex}/AGENTS.md" = instructions.codex;
        "${dirs.pi}/AGENTS.md" = instructions.pi;
        "${dirs.piT3}/AGENTS.md" = instructions.pi;
        "${home}/.gemini/config/AGENTS.md" = instructions.antigravity;
      };
      userAntigravity =
        if instructed && instructions.antigravity != "" then instructedAntigravity else antigravity;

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
          mycroft = {
            command = lib.getExe cfg.phone.mycroft.mcpPackage;
            args = [
              "--port"
              (toString user.phoneMcpPort)
            ];
            description = "Your person's phone, in the Mycroft app: send them a file, where an audio file arrives as a voice note, render an HTML page, suggest replies, or react to the last message they sent. Only the main Mycroft thread can use it.";
          };
        };
      env =
        vm.proxyEnvFor user.proxyPort
        // caEnv
        // lib.genAttrs cfg.credentials (n: "TS_EGRESS_PLACEHOLDER_${n}")
        // lib.mapAttrs (_: n: "TS_EGRESS_PLACEHOLDER_${n}") cfg.brokerCredentials
        // lib.optionalAttrs user.homeAssistant { HASS_SERVER = fronts.ha; }
        // lib.optionalAttrs (user.scope == "members") {
          SWAMP_SERVE_URL = fronts.swamp;
          SWAMP_API_KEY = "TS_EGRESS_PLACEHOLDER_SWAMP_API_KEY";
          SWAMP_NO_TELEMETRY = "1";
          SWAMP_NO_INBOX_NOTICE = "1";
          SWAMP_NO_UPDATE_CHECK = "1";
        }
        // lib.optionalAttrs user.phone {
          MYCROFT_PHONE_TOKEN_FILE = mycroftToken user;
          MYCROFT_PUBLIC_URL = mycroftPublicUrl user;
          MYCROFT_STATE_DIR = mycroftState user;
        }
        // lib.optionalAttrs user.browser {
          MYCROFT_BROWSER_STATE_DIR = browserState user;
          MYCROFT_BROWSER_RUNTIME_DIR = browserRuntime user;
          MYCROFT_BROWSER_WORKSPACE_DIR = browserWorkspace user;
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
        model = clientDefaults.codex;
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
            config = lib.optionalAttrs (user.bank != null) { binaryPath = "${t3Pi user}"; };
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
            config.binaryPath = lib.getExe userAntigravity;
          };
        };
      }
      // lib.optionalAttrs (user.scope == "members") {
        environmentName = name;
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
        "del(.${key}.household, .${key}.phone, .${key}.mycroft) | if $managed[0].${key}.mycroft then .${key}.mycroft = $managed[0].${key}.mycroft else . end";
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
              defaults = piDefaults clientDefaults;
            }
            + lib.optionalString (user.scope == "members") ''
              if [ ! -e ${rel dir}/.astra-default-applied ]; then
                ${jq} '
                  if .defaultProvider == "cliproxy" and .defaultModel == "gpt-6.2-sol"
                  then .defaultModel = ${builtins.toJSON clientDefaults.pi}
                  else .
                  end
                ' ${rel dir}/settings.json > ${rel dir}/settings.json.new
                mv ${rel dir}/settings.json.new ${rel dir}/settings.json
                touch ${rel dir}/.astra-default-applied
              fi
            ''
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
          + lib.concatStrings (
            lib.mapAttrsToList (
              absolute: text: writeConfig absolute (pkgs.writeText (baseNameOf absolute) text)
            ) instructionFiles
          )
          + lib.optionalString (user.bank != null) (
            writeConfig "${home}/.hindsight/coding-agent.json" (hindsightConfig user)
            + writeConfig "${dirs.piT3}/epimetheus/config.jsonc" (piMemory user)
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
        ${exports (
          env
          // lib.optionalAttrs (user.phone && user.backgroundPromptsSha256 != null) {
            MYCROFT_SOCKET = mycroftSocket user;
          }
        )}
        fi
      '';
      environment.interactiveShellInit = ''
        if [ "''${XDG_RUNTIME_DIR-}" = /run/user/0 ] &&
           [ "''${DBUS_SESSION_BUS_ADDRESS-}" = unix:path=/run/user/0/bus ] &&
           [ "$(id -u)" = ${toString uid} ]; then
          export XDG_RUNTIME_DIR=${env.XDG_RUNTIME_DIR}
          export DBUS_SESSION_BUS_ADDRESS=${env.DBUS_SESSION_BUS_ADDRESS}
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
            t3Providers
            ++ [
              userAntigravity
              t3
              pkgs.git
              pkgs.bash
            ]
            ++ lib.optionals (user.scope == "members") [
              agents.swamp
              pkgs.shop-cli
            ]
            ++ lib.optionals user.browser [
              cfg.browser.package
            ];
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
    enable = lib.mkEnableOption "Moot wrights in a stead";

    enableBaseWright = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Run a wright named after the stead in addition to any member wrights.";
    };

    name = lib.mkOption {
      type = lib.types.strMatching "[a-z][a-z0-9-]{0,15}";
      default = config.networking.hostName;
      defaultText = lib.literalExpression "config.networking.hostName";
      description = "Stead identity and, when enabled, the base wright's Unix name.";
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
        lib.types.submodule (
          { config, ... }:
          {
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
                  Whether to run mycroft-server for the member's phone and register
                  mycroft-mcp as `mycroft` in the member's harnesses. The splitter
                  sends `/mycroft/` to mycroft-server and the rest to T3.
                '';
              };
              browser = lib.mkOption {
                type = lib.types.bool;
                default = false;
                description = ''
                  Whether to run a persistent Camoucat browser daemon and private
                  CPU-only Selkies Wayland display service for the member under
                  their own wright UID, and expose the `browser` CLI and session
                  environment in their shells and T3 server.
                '';
              };
              browserViewer = lib.mkOption {
                type = lib.types.bool;
                default = false;
                description = ''
                  Whether to expose the member's private Selkies display through an
                  authenticated per-member viewer gate and advertise its origin to
                  the member's Mycroft phone server. Requires both `browser` and `phone`.
                '';
              };
              phoneBootstrap = lib.mkEnableOption "letting Mycroft create the member's main thread";
              backgroundPromptsSha256 = lib.mkOption {
                type = lib.types.nullOr (lib.types.strMatching "[0-9a-f]{64}");
                default = null;
                description = ''
                  SHA-256 of the reviewed server/background-prompts.json in ~/mycroft/src.
                  Set only on a fresh project to prepare idle threads and disabled schedules
                  before pairing. Null keeps the existing phone bootstrap behavior.
                '';
              };
              splitterPort = lib.mkOption {
                type = lib.types.port;
                description = "Port the member's splitter listens on at the guest address, the member node's target when `phone` is on.";
              };
              viewerPort = lib.mkOption {
                type = lib.types.port;
                default = config.splitterPort + 100;
                defaultText = lib.literalExpression "splitterPort + 100";
                description = "Port the member's browser viewer gate listens on at the guest address when `browserViewer` is on.";
              };
              phoneMcpPort = lib.mkOption {
                type = lib.types.port;
                description = "Loopback port of the phone backend's agent MCP server, registered as `mycroft` in the member's harnesses.";
              };
              bank = lib.mkOption {
                type = lib.types.strMatching "[a-z][a-z0-9-]*";
                description = ''
                  Hindsight bank that the member's main Mycroft thread in Claude Code or Pi
                  retains into and recalls from, through the moot-hindsight front.
                  Claude checks ~/mycroft/<id>/main-thread on each hook. Pi
                  checks it at launch and skips forks. Restart the Pi provider
                  after changing the binding. Delegated threads are excluded.
                '';
              };
            };
          }
        )
      );
    };

    mailboxes = lib.mkOption {
      default = { };
      description = ''
        Mailboxes of member wrights, by member id. A member with one gets
        himalaya and Neverest, their config, and a user timer per configured
        account that runs `neverest -a <account> sync` every 5 minutes once
        that account has been initialized with `neverest init`. Neverest logs
        in through the member's node proxy with password placeholder
        TS_EGRESS_PLACEHOLDER_MAIL_<ID> (and TS_EGRESS_PLACEHOLDER_MAIL_<ID>_<ACCOUNT>
        for entries in `extra`), which ward's egress replaces with the real
        secret. Each account's store lives in its own directory named for its
        address and servers: changing them starts a new store that needs its
        own `neverest init`, and the timer leaves the old one, kept for
        recovery, alone.
      '';
      type = lib.types.attrsOf (
        lib.types.submodule {
          options = mailboxOptions // {
            extra = lib.mkOption {
              default = { };
              type = lib.types.attrsOf (lib.types.submodule { options = mailboxOptions; });
              description = "Further mail accounts of the member by account name, such as `mycroft`, each with its own store, sync timer and placeholder.";
            };
          };
        }
      );
    };

    phone.mycroft = {
      serverPackage = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.mycroft-server or null;
        defaultText = lib.literalExpression "pkgs.mycroft-server or null";
        description = "The Mycroft server that members with `phone` run, mycroft-server. Its system unit gets `MISTRAL_API_KEY=TS_EGRESS_PLACEHOLDER_MISTRAL_API_KEY`, `MYCROFT_STT_PROVIDERS=mistral`, and `MYCROFT_STT_CA_BUNDLE_FILE` pointing at the guest's CA bundle for ward's Mistral realtime transcription egress.";
      };
      mcpPackage = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.mycroft-mcp or null;
        defaultText = lib.literalExpression "pkgs.mycroft-mcp or null";
        description = "The stdio MCP shim that members with `phone` register as `mycroft`, mycroft-mcp.";
      };
    };

    browser = {
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.mycroft-browser or null;
        defaultText = lib.literalExpression "pkgs.mycroft-browser or null";
        description = "The Mycroft browser package providing `browser` and `browser-daemon` for members with `browser` enabled.";
      };
      selkiesPackage = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.selkies or null;
        defaultText = lib.literalExpression "pkgs.selkies or null";
        description = "The Selkies package providing the private CPU-only Wayland display service for members with `browser` enabled.";
      };
      viewerOwnerLogins = lib.mkOption {
        type = lib.types.attrsOf lib.types.str;
        default = (import ../../config/moot-broker-members.nix).members;
        defaultText = lib.literalExpression "(import ../../config/moot-broker-members.nix).members";
        description = "Mapping from untagged Tailscale user login to member id used to authorize per-member browser viewer gates.";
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

    brokerCredentials = lib.mkOption {
      type = lib.types.attrsOf (lib.types.strMatching "BRK_[A-Z2-7]{8}");
      default = { };
      description = "Environment variable names mapped to ts-broker credential names for this stead.";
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

    instructions = {
      extraFiles = lib.mkOption {
        type = lib.types.listOf lib.types.path;
        default = [ ];
        description = "Markdown files appended to every harness's global instructions for the base wright, in order.";
      };
      extraText = lib.mkOption {
        type = lib.types.lines;
        default = "";
        description = "Shared global instruction text for the base wright's harnesses, before `extraFiles`.";
      };
      antigravity = {
        extraFiles = lib.mkOption {
          type = lib.types.listOf lib.types.path;
          default = [ ];
          description = "Additional Markdown files appended only to Antigravity's global instructions.";
        };
        extraText = lib.mkOption {
          type = lib.types.lines;
          default = "";
          description = "Additional instruction text appended only to Antigravity's global instructions.";
        };
      };
    };
    devTools.enable = lib.mkEnableOption "the command-line tools the operator's agent skills expect on a software-work stead";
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
            assertion = lib.all (
              user:
              let
                extraNames = lib.attrNames user.mailbox.extra;
                stores = map (acct: mailStore user acct.mailbox) (mailAccounts user);
              in
              lib.all (n: n != user.id && builtins.match "[a-z][a-z0-9-]*" n != null) extraNames
              && lib.length (lib.unique stores) == lib.length stores
            ) mailMembers;
            message = "modules.microvm-guest.mootWright.mailboxes extra accounts must use lowercase names distinct from the member id and have distinct store paths.";
          }
          {
            assertion = lib.all (
              user: user.backgroundPromptsSha256 == null || (user.phone && user.phoneBootstrap)
            ) members;
            message = "Mycroft background prompts require phone and phoneBootstrap on the same member.";
          }
          {
            assertion = !hasBackgroundTasks || config.time.timeZone != null;
            message = "Mycroft background prompts require a configured time.timeZone.";
          }
          {
            assertion =
              !hasBackgroundTasks || (cfg.phone.mycroft.serverPackage.supportsBackgroundTasks or false);
            message = "Mycroft background prompts require a server with pair --check-ready support.";
          }
          {
            assertion = phoneMembers == [ ] || cfg.phone.mycroft.serverPackage != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) phoneMembers
            } have the Mycroft server on, but mootWright.phone.mycroft.serverPackage is null.";
          }
          {
            assertion = phoneMembers == [ ] || cfg.phone.mycroft.mcpPackage != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) phoneMembers
            } have the Mycroft server on, but mootWright.phone.mycroft.mcpPackage is null.";
          }
          {
            assertion = browserMembers == [ ] || cfg.browser.package != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) browserMembers
            } have the browser on, but mootWright.browser.package is null.";
          }
          {
            assertion = browserMembers == [ ] || cfg.browser.selkiesPackage != null;
            message = "modules.microvm-guest.mootWright: ${
              lib.concatMapStringsSep ", " (user: user.name) browserMembers
            } have the browser on, but mootWright.browser.selkiesPackage is null.";
          }
          {
            assertion = lib.all (user: !user.browserViewer || (user.browser && user.phone)) members;
            message = "modules.microvm-guest.mootWright: browserViewer requires both browser and phone on the same member: ${
              lib.concatMapStringsSep ", " (user: user.name) (
                lib.filter (user: user.browserViewer && !(user.browser && user.phone)) members
              )
            }";
          }
          {
            assertion = lib.all (user: lib.length (ownerLoginsFor user.id) == 1) viewerMembers;
            message = "modules.microvm-guest.mootWright: browserViewer requires a unique owner login mapping in browser.viewerOwnerLogins for: ${
              lib.concatMapStringsSep ", " (user: user.name) (
                lib.filter (user: lib.length (ownerLoginsFor user.id) != 1) viewerMembers
              )
            }";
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
          mootViewerGate = lib.mkIf (activeViewerMembers != [ ]) {
            enable = true;
            tapHostAddress = vm.network.hostAddress;
            guestAddress = vm.network.guestAddress;
            inherit tailnet;
            manageNftables = true;
            members = lib.listToAttrs (
              map (
                user:
                let
                  logins = ownerLoginsFor user.id;
                in
                lib.nameValuePair user.id {
                  enable = true;
                  inherit (user)
                    id
                    name
                    uid
                    viewerPort
                    ;
                  ownerLogin = if lib.length logins == 1 then lib.head logins else "";
                }
              ) activeViewerMembers
            );
          };
          mootVm = {
            enable = true;
            network.ingressPorts = map ingressPort wrights ++ viewerGate.ingressPorts;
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
          }
          // lib.optionalAttrs cfg.devTools.enable { ghq.root = "~/src"; };
        };
        programs.direnv.enable = cfg.devTools.enable;
        programs.nix-ld = lib.mkIf cfg.devTools.enable {
          enable = true;
          libraries = [
            pkgs.stdenv.cc.cc
            pkgs.openssl
            pkgs.glib
          ];
        };

        environment.systemPackages =
          providers
          ++ [
            t3
            pkgs.harness-plugins-sync
            nixbotCli
          ]
          ++ lib.optionals cfg.devTools.enable [
            pkgs.babashka
            pkgs.gh
            pkgs.ghq
            pkgs.brepl
            inputs.tmux-buddy.packages.${pkgs.stdenv.hostPlatform.system}.default
            inputs.git-lines.packages.${pkgs.stdenv.hostPlatform.system}.default
            pkgs.ast-grep
            pkgs.difftastic
            pkgs.sqlite
            pkgs.shellcheck
            pkgs.zip
            pkgs.unzip
            pkgs.pandoc
            pkgs.python3
            pkgs.firefox
            pkgs.geckodriver
            pkgs.chromium
            pkgs.chromedriver
            pkgs.spel
            pkgs.hindsight-cli
          ]
          ++ cfg.extraPackages;
        nix = {
          settings = {
            max-jobs = cfg.nix.maxJobs;
            builders-use-substitutes = builder != null;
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
                pkgs.shop-cli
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
        nix.settings.allowed-users = [ "root" ] ++ lib.optional cfg.enableBaseWright name;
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
        users.users = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair user.name {
              packages = [ cfg.phone.mycroft.serverPackage ];
            }
          ) phoneMembers
        );
        systemd = lib.mkMerge (
          map (user: {
            services.${splitterUnit user} = {
              description = "Send ${user.name}'s tailnet HTTPS at /mycroft/ to the Mycroft server and the rest to T3";
              serviceConfig = {
                User = user.name;
                Group = user.name;
                ExecStart = "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${splitterConfig user}";
                Restart = "on-failure";
                RestartSec = 5;
              };
            };
            sockets.${splitterUnit user} = {
              description = "Hold ${user.name}'s splitter port for the splitter";
              wantedBy = [ "sockets.target" ];
              socketConfig = {
                ListenStream = "${vm.network.guestAddress}:${toString user.splitterPort}";
                FreeBind = true;
              };
            };
            services.${mycroftUnit user} = {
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
              environment =
                bootstrapEnv user
                // lib.optionalAttrs (viewerEnabled user) {
                  MYCROFT_BROWSER_VIEWER_URL = viewerGate.memberViewerUrls.${user.id};
                }
                // {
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
            };
          }) phoneMembers
        );
      })

      (lib.mkIf (browserMembers != [ ]) {
        fonts.packages = [
          pkgs.dejavu_fonts
          pkgs.liberation_ttf
        ];
        users.users = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair user.name {
              packages = [ cfg.browser.package ];
            }
          ) browserMembers
        );
        environment.etc = lib.listToAttrs (
          map (
            user:
            lib.nameValuePair (browserEnvFile user.name) {
              text = lib.concatStrings (
                lib.mapAttrsToList (k: v: "${k}=${lib.escapeShellArg v}\n") (browserDaemonEnv user)
              );
            }
          ) browserMembers
        );
        systemd.user.services = lib.listToAttrs (
          lib.concatMap (
            user:
            let
              displayUnit = browserDisplayUnit user;
              daemonUnit = browserDaemonUnit user;
              runtime = browserRuntime user;
              waylandRuntime = browserWaylandRuntime user;
            in
            [
              (lib.nameValuePair displayUnit {
                description = "Private CPU-only Selkies Wayland display for ${user.name}'s Mycroft browser";
                wantedBy = [ "default.target" ];
                wants = [ "${daemonUnit}.service" ];
                unitConfig = {
                  ConditionUser = user.name;
                  ConditionPathExists = "/etc/${browserEnvFile user.name}";
                };
                environment = {
                  XDG_RUNTIME_DIR = waylandRuntime;
                }
                // lib.optionalAttrs (viewerEnabled user) {
                  SELKIES_ALLOWED_ORIGINS = viewerGate.memberViewerOrigins.${user.id};
                };
                serviceConfig = {
                  Type = "exec";
                  UMask = "0077";
                  UnsetEnvironment = [
                    "DISPLAY"
                    "XAUTHORITY"
                    "WAYLAND_DISPLAY"
                  ];
                  ExecStartPre = "${browserDisplayPrepare} ${runtime} ${waylandRuntime}";
                  ExecStart = browserDisplayExecStart user;
                  ExecStartPost = "${browserDisplayWait} ${runtime} ${waylandRuntime}";
                  ExecStopPost = "${browserDisplayCleanup} ${runtime} ${waylandRuntime}";
                  TimeoutStopSec = 15;
                  Restart = "on-failure";
                  RestartSec = 5;
                };
              })
              (lib.nameValuePair daemonUnit {
                description = "Persistent Mycroft browser daemon for ${user.name}";
                wantedBy = [ "default.target" ];
                bindsTo = [ "${displayUnit}.service" ];
                after = [ "${displayUnit}.service" ];
                unitConfig = {
                  ConditionUser = user.name;
                  ConditionPathExists = "/etc/${browserEnvFile user.name}";
                };
                restartTriggers = [ config.environment.etc.${browserEnvFile user.name}.source ];
                serviceConfig = {
                  Type = "exec";
                  UMask = "0077";
                  EnvironmentFile = "/etc/${browserEnvFile user.name}";
                  UnsetEnvironment = [
                    "DISPLAY"
                    "XAUTHORITY"
                  ];
                  ExecStart = lib.getExe' cfg.browser.package "browser-daemon";
                  ExecStartPost = browserDaemonWait;
                  TimeoutStopSec = 30;
                  Restart = "on-failure";
                  RestartSec = 5;
                };
              })
            ]
          ) browserMembers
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
          lib.concatMap (
            user:
            map (
              account:
              lib.nameValuePair account.unit {
                description = "Sync ${account.mailbox.address} and send what himalaya queued";
                unitConfig = {
                  ConditionUser = user.name;
                  ConditionPathExists = "${mailStore user account.mailbox}/local/neverest.json";
                };
                serviceConfig = {
                  Type = "oneshot";
                  ExecStart = "${lib.getExe pkgs.neverest} -a ${account.name} sync";
                  SuccessExitStatus = 3;
                };
              }
            ) (mailAccounts user)
          ) mailMembers
        );
        systemd.user.timers = lib.listToAttrs (
          lib.concatMap (
            user:
            map (
              account:
              lib.nameValuePair account.unit {
                description = "Sync ${account.mailbox.address} every 5 minutes";
                wantedBy = [ "timers.target" ];
                unitConfig.ConditionUser = user.name;
                timerConfig.OnCalendar = "*:0/5";
              }
            ) (mailAccounts user)
          ) mailMembers
        );
      })
    ]
  );
}

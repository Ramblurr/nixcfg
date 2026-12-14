inputs: [
  (
    _final: prev:
    let
      # Get pkgs-lib
      pkgs-lib = prev.callPackage ../lib/pkgs.nix { flake-inputs = inputs; };
    in
    {
      bb-desktop = prev.callPackage ./bb-desktop/package.nix { inherit pkgs-lib; };
      # Every host, stable ones included, builds Caddy from the unstable channel,
      # so one go.mod serves all hosts. See pkgs/caddy/README.md.
      caddy-with-security = prev.callPackage ./caddy/package.nix {
        inherit (inputs.nixpkgs.legacyPackages.${prev.stdenv.hostPlatform.system}) caddy;
      };
      cast-pick = prev.callPackage ./cast-pick/package.nix { };
      fleet-explorer = prev.callPackage ./fleet-explorer/package.nix { };
      footswitch-right = prev.callPackage ./footswitch-right/package.nix { };
      motd = prev.callPackage ./motd/package.nix { };
      neogrok = prev.callPackage ./neogrok/package.nix { };
      neverest = prev.callPackage ./neverest/package.nix { };
      code-search-mcp = prev.callPackage ./code-search-mcp/package.nix {
        clojureNixLocker = inputs.clojure-nix-locker;
        pkgs = prev;
      };
      goqlprinter = prev.callPackage ./goqlprinter/package.nix { };
      himalaya = prev.himalaya.overrideAttrs (
        import ./himalaya/package.nix { inherit (prev) fetchFromGitHub rustPlatform; }
      );
      t3-dots-bridge = prev.callPackage ./t3-dots-bridge/package.nix {
        clojureNixLocker = inputs.clojure-nix-locker;
        pkgs = prev;
      };
      mycroft-server = prev.callPackage ./mycroft/server.nix {
        clojureNixLocker = inputs.clojure-nix-locker;
        inherit (inputs.nixpkgs.legacyPackages.${prev.stdenv.hostPlatform.system}) jdk27;
        pkgs = prev;
      };
      mycroft-mcp = prev.callPackage ./mycroft/mcp.nix { };
      kagi-search = prev.callPackage ./kagi-search/package.nix { };
      konveyor = prev.callPackage ./konveyor.nix { };
      keybr-standalone = prev.callPackage ./keybr-standalone/package.nix { };
      label-fonts = prev.callPackage ./label-fonts/package.nix { };
      # Work item 065: ML uploads retained one image buffer per request on Node 24.19.
      # Notes: .scratch-org/065-immich/philip-import-records/ml-upload-retention-fix.org
      # Node 24.20 fixes this upstream: https://github.com/nodejs/node/pull/63577
      # Temporary until primary nixpkgs includes that fix. Then remove both overrides,
      # switch tests/immich-blob-retention.nix to pkgs.nodejs, and require the
      # immich-blob-retention check to pass with the unoverridden Immich package.
      immich-nodejs = inputs.nixpkgs-mine.legacyPackages.${prev.stdenv.hostPlatform.system}.nodejs_24;
      immich = prev.immich.override { nodejs = _final.immich-nodejs; };
      nvidia-driver = prev.lib.callPackageWith (prev // { inherit pkgs-lib; }) ./nvidia/package.nix {
        kernelPackages = prev.linuxPackages;
      };
      # TODO: remove when nixpkgs Jet works with GraalVM 25.2.4.
      jet =
        if prev.stdenv.hostPlatform.system == "x86_64-linux" then
          prev.stdenvNoCC.mkDerivation (finalAttrs: {
            pname = "jet";
            inherit (prev.jet) version;
            src = prev.fetchurl {
              url = "https://github.com/borkdude/jet/releases/download/v${finalAttrs.version}/jet-${finalAttrs.version}-linux-amd64.tar.gz";
              hash = "sha256-QR5ly+bqlOpplOInI8vHOEPHFeKYKMs/uMpsWvY5po0=";
            };
            sourceRoot = ".";
            dontConfigure = true;
            dontBuild = true;
            installPhase = ''
              runHook preInstall
              install -Dm755 jet $out/bin/jet
              runHook postInstall
            '';
            meta = prev.jet.meta // {
              sourceProvenance = [ prev.lib.sourceTypes.binaryNativeCode ];
            };
          })
        else
          prev.jet;
      terraform-provider-powerdns = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./terraform-providers/powerdns.nix { };
      terraform-provider-desec = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./terraform-providers/desec.nix { };
      terraform-provider-garage = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./terraform-providers/garage.nix { };
      opentofu-powerdns = prev.opentofu.withPlugins (_plugins: [ _final.terraform-provider-powerdns ]);
      opentofu-garage = prev.opentofu.withPlugins (_plugins: [ _final.terraform-provider-garage ]);
      opentofu-dns = prev.opentofu.withPlugins (_plugins: [
        _final.terraform-provider-desec
        _final.terraform-provider-powerdns
      ]);
      # webkitgtk_4_0' has been removed, port to `libsoup_3` and switch to `webkitgtk_4_1
      #java-mission-control = prev.callPackage ./java-mission-control { };
      netns-proxy = prev.callPackage ./netns-proxy.nix { };
      ts-plug = prev.callPackage ./ts-plug/package.nix { };
      ts-egress = prev.callPackage ./ts-egress/package.nix { };
      ts-broker = prev.callPackage ./ts-broker/package.nix {
        clojureNixLocker = inputs.clojure-nix-locker;
        pkgs = prev;
      };
      mcp-inspector = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./mcp-inspector/package.nix { };
      betterunsubscribe = prev.callPackage ./betterunsubscribe.nix { };
      paperless-gpt = prev.callPackage ./paperless-gpt/package.nix { };
      thunderbird-ai-bridge = prev.callPackage ./thunderbird-ai-bridge.nix { };
      harness-plugins-sync = prev.callPackage ./harness-plugins-sync/package.nix {
        clojureNixLocker = inputs.clojure-nix-locker;
        pkgs = prev;
      };
      t3code =
        let
          llmAgents = inputs.llm-agents.packages.${prev.stdenv.hostPlatform.system};
        in
        prev.callPackage ./t3code/package.nix {
          inherit pkgs-lib;
          inherit (llmAgents)
            codex
            claude-code
            cursor-agent
            grok
            opencode
            ;
          t3code-unwrapped = prev.callPackage ./t3code/unwrapped.nix {
            inherit (llmAgents) formatelf versionCheckHomeHook;
          };
        };
      t3code-desktop = prev.callPackage ./t3code-desktop/package.nix { inherit (_final) t3code; };
      pi-web = prev.callPackage ./pi-web/package.nix { };
      pi-nrepl = prev.callPackage ./pi/pi-nrepl/package.nix { };
      pi-hashline-edit-pro = prev.callPackage ./pi/pi-hashline-edit-pro/package.nix { };
      epimetheus = prev.callPackage ./pi/epimetheus/package.nix { };
      pi-mcp-adapter = prev.callPackage ./pi/pi-mcp-adapter/package.nix { };
      pi-link = prev.callPackage ./pi/pi-link/package.nix { };
      pi-lens = prev.callPackage ./pi/pi-lens/package.nix { };
      pi-fff = prev.callPackage ./pi/pi-fff/package.nix { };
      pi-goal-x = prev.callPackage ./pi/pi-goal-x/package.nix { };
      pi-reload = prev.callPackage ./pi/pi-reload/package.nix { };
      pi-speak = prev.callPackage ./pi/pi-speak/package.nix { };
      pi-heartbeat = prev.callPackage ./pi/pi-heartbeat/package.nix { };
      pi-ghost = prev.callPackage ./pi/pi-ghost/package.nix { };
      brepl-balance = prev.callPackage ./pi/brepl-balance/package.nix { };
      pi-link-control = prev.callPackage ./pi/pi-link-control/package.nix { };
      pi-openai-fast = prev.callPackage ./pi/pi-openai-fast/package.nix { };
      pi-subq = prev.callPackage ./pi/pi-subq/package.nix { };
      pi-sexp-edit = prev.callPackage ./pi/pi-sexp-edit/package.nix { };
      pi-matrix-relay = prev.callPackage ./pi/pi-matrix-relay/package.nix { };
      glimpseui = prev.callPackage ./glimpseui/package.nix { };
      ucp-cli = prev.callPackage ./ucp-cli/package.nix { };
      link-cli = prev.callPackage ./link-cli/package.nix { };
      mcp-qobuz = prev.callPackage ./mcp-qobuz/package.nix { inherit (_final) kud-qobuz; };
      qobuz-cli = prev.callPackage ./qobuz-cli/package.nix { inherit (_final) kud-qobuz; };
      kud-qobuz = prev.callPackage ./kud-qobuz/package.nix { };
      udpbroadcastrelay = prev.callPackage ./udpbroadcastrelay.nix { };
      brepl = prev.lib.callPackageWith (prev // { inherit pkgs-lib; }) ./brepl/package.nix { };
      spel = prev.callPackage ./spel/package.nix {
        clojureNixLocker = inputs.clojure-nix-locker;
        pkgs = prev;
        # Keep the Java bindings paired with the same browsers on both channels.
        playwright-driver =
          inputs.nixpkgs.legacyPackages.${prev.stdenv.hostPlatform.system}.playwright-driver;
      };
      spdx-util = prev.lib.callPackageWith (prev // { inherit pkgs-lib; }) ./spdx-util/package.nix { };
      nixbot-cli = prev.lib.callPackageWith (prev // { inherit pkgs-lib; }) ./nixbot-cli/package.nix { };
      firefox-mcp = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./firefox-mcp/package.nix { };
      hindsight-cli = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./hindsight-cli/package.nix { };
      hindsight-coding-agents = prev.callPackage ./hindsight-coding-agents/package.nix { };
      hs-decide-1-flash = prev.callPackage ./hindsight-decision/model.nix { };
      hindsight-decision = prev.pkgsCuda.python3Packages.callPackage ./hindsight-decision/package.nix {
        vllm = prev.callPackage ./hindsight-decision/vllm.nix { };
        inherit (_final) hs-decide-1-flash;
      };
      #linux-voice-assistant = (import ./linux-voice-assistant.nix) prev;
      linux-voice-assistant-unstable = prev.lib.callPackageWith (
        prev // { inherit pkgs-lib; }
      ) ./linux-voice-assistant-unstable/package.nix { };
      youtube-to-rss = prev.callPackage ./youtube-to-rss/package.nix { };
      cache-push = prev.callPackage ./cache-push.nix { };
      fleet-deploy = prev.callPackage ./deploy/package.nix { };
      land = prev.callPackage ./land/package.nix { };
      tower = prev.callPackage ./tower/package.nix { };
      swhkd = prev.callPackage ./swhkd { };
      qobuz-dl = prev.callPackage ./qobuz-dl.nix { };
      waytray = prev.callPackage ./waytray.nix { };

      # 2026-01: disabled due to not building, they want poetry1 but nixpkgs only has poetry 2
      # ref: https://github.com/gtronset/beets-filetote/pull/202
      #beets-dynamicrange = prev.callPackage ./beets-dynamicrange.nix {
      #  #beets = prev.beetsPackages.beets-minimal;
      #  beets = prev.beets-minimal;
      #};
    }
  )
]

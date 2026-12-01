{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  extendedPkgs = import inputs.nixpkgs {
    system = pkgs.stdenv.hostPlatform.system;
    config.allowUnfree = true;
    overlays = [ (import ../lib inputs) ];
  };
  baseSettings = {
    enable = true;
    listenAddress = "192.0.2.10";
    listenInterface = "svc";
    allowedIPv4Ranges = [
      "192.0.2.20/32"
      "198.51.100.0/24"
    ];
  };
  evaluate =
    settings:
    (inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      specialArgs.lib = extendedPkgs.lib;
      modules = [
        inputs.impermanence.nixosModules.impermanence
        ../modules/motd.nix
        ../modules/services/subwave-analyzer.nix
        {
          options = {
            modules.impermanence.enable = lib.mkOption {
              type = lib.types.bool;
              default = false;
            };
            repo.secrets.global.nodes.mali.dataCIDR = lib.mkOption { type = lib.types.str; };
          };
        }
        {
          nixpkgs.pkgs = extendedPkgs;
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          hardware.nvidia-container-toolkit.suppressNvidiaDriverAssertion = true;
          modules.impermanence.enable = true;
          environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
          repo.secrets.global.nodes.mali.dataCIDR = "192.0.2.1/24";
          modules.services.subwave-analyzer = settings;
        }
      ];
    }).config;
  evaluates = cfg: (builtins.tryEval cfg.system.build.toplevel.drvPath).success;
  wildcardMessage = "modules.services.subwave-analyzer.listenAddress must not be a wildcard";
  rejectedFor =
    overrides:
    map (entry: entry.message) (
      lib.filter (entry: !entry.assertion) (evaluate (baseSettings // overrides)).assertions
    );

  local = evaluate baseSettings;
  shared = evaluate (baseSettings // { cacheNfsShare = "fast/services/subwave-cache"; });
  loopback = evaluate (
    baseSettings
    // {
      listenAddress = "127.0.0.1";
      port = 18084;
    }
  );

  container = shared.virtualisation.oci-containers.containers.subwave-analyzer;
  unit = shared.systemd.services.podman-subwave-analyzer;
  localContainer = local.virtualisation.oci-containers.containers.subwave-analyzer;
  localUnit = local.systemd.services.podman-subwave-analyzer;
  cacheMount = "mnt-mali-fast-services-subwave\\x2dcache.mount";
  cdiGenerator = "nvidia-container-toolkit-cdi-generator.service";
  healthCmdFor =
    c:
    lib.removePrefix "--health-cmd=" (
      lib.findFirst (lib.hasPrefix "--health-cmd=") ""
        c.virtualisation.oci-containers.containers.subwave-analyzer.extraOptions
    );
  healthServer = pkgs.writeText "subwave-analyzer-fake-health.py" ''
    import http.server
    import json
    import sys

    status, body = int(sys.argv[2]), sys.argv[3].encode()


    class Handler(http.server.BaseHTTPRequestHandler):
        def do_GET(self):
            self.send_response(status if self.path == "/health" else 404)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def log_message(self, *args):
            pass


    http.server.HTTPServer(("127.0.0.1", int(sys.argv[1])), Handler).serve_forever()
  '';
in
assert lib.assertMsg (evaluates local && evaluates shared) "Both cache modes must fully evaluate";
assert lib.assertMsg (
  container.image
  # renovate: docker-image
  == "ghcr.io/perminder-klair/subwave-analyzer-cuda:1.34.0@sha256:a0874a8800574d2291371773360632242548f38893171856441b086145e1c8e1"
) "Default image must be the digest-pinned 1.34.0 CUDA build";
assert lib.assertMsg (
  container.devices == [ "nvidia.com/gpu=0" ] && shared.hardware.nvidia-container-toolkit.enable
) "Container must receive the GPU through CDI";
assert lib.assertMsg (
  builtins.elem cdiGenerator unit.after && builtins.elem cdiGenerator unit.requires
) "Container must start after the CDI spec is generated";
assert lib.assertMsg (
  container.networks == [ "host" ] && container.ports == [ ]
) "Analyzer must use host networking so the INPUT firewall rule governs its port";
assert lib.assertMsg (
  container.cmd == [
    "/opt/server/venv/bin/uvicorn"
    "server:app"
    "--host"
    "192.0.2.10"
    "--port"
    "4084"
  ]
) "Uvicorn must listen only on the svc address and configured port";
assert lib.assertMsg (lib.hasInfix "http://192.0.2.10:4084/health" (
  healthCmdFor shared
)) "Healthcheck must probe the listen address";
assert lib.assertMsg
  (builtins.elem "d /var/lib/subwave-analyzer 0750 10001 10001 -" shared.systemd.tmpfiles.rules)
  "HF cache must be owned by the image user 10001:10001";
assert lib.assertMsg (builtins.elem "/var/lib/subwave-analyzer" (
  map (d: d.directory) shared.environment.persistence."/persist".directories
)) "HF cache must persist under impermanence";
assert lib.assertMsg (
  container.volumes == [
    "/var/lib/subwave-analyzer:/opt/analyzer/hf-cache:rw"
    "/mnt/mali/fast/services/subwave-cache/stems:/var/sub-wave-stems:rw"
    "/mnt/mali/fast/services/subwave-cache/transitions:/var/sub-wave/transitions:rw"
    "/mnt/mali/fast/services/subwave-cache/analyze-tmp:/var/sub-wave/analyze-tmp:rw"
  ]
) "Shared cache directories must bind into the container";
assert lib.assertMsg (
  shared.fileSystems."/mnt/mali/fast/services/subwave-cache".device
  == "192.0.2.1:/mnt/fast/services/subwave-cache"
  && shared.fileSystems."/mnt/mali/fast/services/subwave-cache".fsType == "nfs"
) "Shared cache must mount from Mali over NFS";
assert lib.assertMsg (
  builtins.elem cacheMount unit.after
  && builtins.elem cacheMount unit.bindsTo
  &&
    unit.unitConfig.RequiresMountsFor == [
      "/var/lib/subwave-analyzer"
      "/mnt/mali/fast/services/subwave-cache"
    ]
) "Container must bind to the shared cache mount";
assert lib.assertMsg (
  container.environment.ANALYZE_DEVICE == "cuda"
  && container.environment.SUBWAVE_STEMS_DIR == "/var/sub-wave-stems"
) "Analyzer must run on CUDA with the shared stems directory";
assert lib.assertMsg (
  localContainer.volumes == [ "/var/lib/subwave-analyzer:/opt/analyzer/hf-cache:rw" ]
  && !(localContainer.environment ? SUBWAVE_STEMS_DIR)
  && !(local.fileSystems ? "/mnt/mali/fast/services/subwave-cache")
  && localUnit.bindsTo == [ ]
  && localUnit.unitConfig.RequiresMountsFor == [ "/var/lib/subwave-analyzer" ]
) "Without a cache share there is no NFS wiring";
assert lib.assertMsg
  (lib.hasInfix ''iifname "svc" ip saddr { 192.0.2.20/32, 198.51.100.0/24 } tcp dport 4084 accept comment "SUB/WAVE Analyzer"'' shared.networking.firewall.extraInputRules)
  "Firewall must admit only the allowed ranges on svc";
assert lib.assertMsg (
  shared.networking.nftables.tables.subwave-analyzer-guard.family == "inet"
  && lib.hasInfix "priority filter - 1; policy accept;" shared.networking.nftables.tables.subwave-analyzer-guard.content
  && lib.hasInfix ''iifname "lo" accept'' shared.networking.nftables.tables.subwave-analyzer-guard.content
  && lib.hasInfix ''iifname "svc" ip saddr { 192.0.2.20/32, 198.51.100.0/24 } ip daddr 192.0.2.10 tcp dport 4084 accept'' shared.networking.nftables.tables.subwave-analyzer-guard.content
  && lib.hasInfix "ip daddr 192.0.2.10 tcp dport 4084 drop" shared.networking.nftables.tables.subwave-analyzer-guard.content
) "Pre-filter nftables guard must block non-svc interfaces including tailscale0";
assert lib.assertMsg (
  !builtins.elem 4084 shared.networking.firewall.allowedTCPPorts
) "Port must not open on every interface";
assert lib.assertMsg (builtins.elem "podman-subwave-analyzer.service" shared.modules.motd.units)
  "MOTD must list the analyzer unit";
assert lib.assertMsg (
  rejectedFor { listenAddress = "0.0.0.0"; } == [ wildcardMessage ]
  && rejectedFor { listenAddress = "::"; } == [ wildcardMessage ]
) "Wildcard listen addresses must be rejected";
assert lib.assertMsg (
  rejectedFor { image = "ghcr.io/perminder-klair/subwave-analyzer-cuda:1.34.0"; } == [
    "modules.services.subwave-analyzer.image must be pinned by digest"
  ]
) "Tag-only images must be rejected";
assert lib.assertMsg (
  rejectedFor { allowedIPv4Ranges = [ ]; } == [
    "modules.services.subwave-analyzer.allowedIPv4Ranges must not be empty"
  ]
) "Empty source ranges must be rejected";
assert lib.assertMsg (
  rejectedFor { gpuDevice = "/dev/nvidia0"; } == [
    "modules.services.subwave-analyzer.gpuDevice must be an NVIDIA CDI identifier"
  ]
) "Non-CDI GPU devices must be rejected";
assert lib.assertMsg (
  rejectedFor { dataDir = "var/lib/subwave-analyzer"; } == [
    "modules.services.subwave-analyzer.dataDir must be an absolute path"
  ]
) "Relative data directories must be rejected";
pkgs.runCommand "subwave-analyzer-test" { nativeBuildInputs = [ pkgs.python3 ]; } ''
  set -euo pipefail
  health() {
    python3 ${healthServer} 18084 "$1" "$2" &
    server=$!
    for _ in $(seq 50); do
      python3 -c 'import socket; socket.create_connection(("127.0.0.1", 18084), 1)' 2>/dev/null && break
      sleep 0.1
    done
    status=0
    sh -c ${
      lib.escapeShellArg (
        builtins.replaceStrings [ "/opt/server/venv/bin/python" ] [ "python3" ] (healthCmdFor loopback)
      )
    } || status=$?
    kill "$server"
    wait "$server" || true
    return "$status"
  }
  unhealthy() {
    if health "$@"; then
      echo "healthcheck passed for HTTP $1 $2" >&2
      exit 1
    fi
  }
  health 200 '{"ok": true, "engines": ["analyze"], "analyze_loaded": true}'
  unhealthy 200 '{"ok": true, "engines": [], "analyze_loaded": false}'
  unhealthy 200 '{"ok": true, "engines": ["analyze"], "analyze_loaded": false}'
  unhealthy 200 '{"ok": true, "engines": null, "analyze_loaded": true}'
  unhealthy 500 '{"ok": true, "engines": ["analyze"], "analyze_loaded": true}'
  touch "$out"
''

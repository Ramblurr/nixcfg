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

  local = evaluate baseSettings;
  shared = evaluate (baseSettings // { cacheNfsShare = "fast/services/subwave-cache"; });

  container = shared.virtualisation.oci-containers.containers.subwave-analyzer;
  unit = shared.systemd.services.podman-subwave-analyzer;
  localContainer = local.virtualisation.oci-containers.containers.subwave-analyzer;
  localUnit = local.systemd.services.podman-subwave-analyzer;
  cacheMount = "mnt-mali-fast-services-subwave\\x2dcache.mount";
  cdiGenerator = "nvidia-container-toolkit-cdi-generator.service";
in
assert lib.assertMsg (evaluates local && evaluates shared) "Both cache modes must fully evaluate";
assert lib.assertMsg (
  container.image
  == "ghcr.io/perminder-klair/subwave-analyzer-cuda:1.34.0@sha256:a0874a8800574d2291371773360632242548f38893171856441b086145e1c8e1"
) "Default image must be the digest-pinned 1.34.0 CUDA build";
assert lib.assertMsg (
  container.devices == [ "nvidia.com/gpu=0" ] && shared.hardware.nvidia-container-toolkit.enable
) "Container must receive the GPU through CDI";
assert lib.assertMsg (
  builtins.elem cdiGenerator unit.after && builtins.elem cdiGenerator unit.requires
) "Container must start after the CDI spec is generated";
assert lib.assertMsg (
  container.ports == [ "192.0.2.10:4084:8080" ]
) "Port must publish only on the svc address";
assert lib.assertMsg
  (builtins.elem "d /var/lib/subwave-analyzer 0750 10001 10001 -" shared.systemd.tmpfiles.rules)
  "HF cache must be owned by the image user 10001:10001";
assert lib.assertMsg (builtins.elem "/var/lib/subwave-analyzer" (
  map (d: d.directory) shared.environment.persistence."/persist".directories
)) "HF cache must persist under impermanence";
assert lib.assertMsg (
  container.volumes == [
    "/var/lib/subwave-analyzer:/opt/analyzer/hf-cache:rw"
    "/mnt/mali/fast/services/subwave-cache/stems:/var/sub-wave/stems:rw"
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
  container.environment == {
    ANALYZE_DEVICE = "cuda";
    ANALYZE_CONCURRENCY = "2";
    ANALYZE_IDLE_UNLOAD_S = "300";
    ANALYZE_RECYCLE_IDLE_S = "3600";
    SUBWAVE_STEMS_DIR = "/var/sub-wave/stems";
  }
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
  !builtins.elem 4084 shared.networking.firewall.allowedTCPPorts
) "Port must not open on every interface";
assert lib.assertMsg (builtins.elem "podman-subwave-analyzer.service" shared.modules.motd.units)
  "MOTD must list the analyzer unit";
assert lib.assertMsg (
  !evaluates (evaluate (baseSettings // { listenAddress = "0.0.0.0"; }))
  && !evaluates (evaluate (baseSettings // { listenAddress = "::"; }))
) "Wildcard listen addresses must be rejected";
assert lib.assertMsg (
  !evaluates (
    evaluate (baseSettings // { image = "ghcr.io/perminder-klair/subwave-analyzer-cuda:1.34.0"; })
  )
) "Tag-only images must be rejected";
assert lib.assertMsg (
  !evaluates (evaluate (baseSettings // { allowedIPv4Ranges = [ ]; }))
) "Empty source ranges must be rejected";
assert lib.assertMsg (
  !evaluates (evaluate (baseSettings // { gpuDevice = "/dev/nvidia0"; }))
) "Non-CDI GPU devices must be rejected";
assert lib.assertMsg (
  !evaluates (evaluate (baseSettings // { dataDir = "var/lib/subwave-analyzer"; }))
) "Relative data directories must be rejected";
pkgs.runCommand "subwave-analyzer-evaluation" { } "touch $out"

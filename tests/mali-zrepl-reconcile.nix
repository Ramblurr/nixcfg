{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  mkEvaluated =
    reconcileConfig:
    inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      modules = [
        ../modules/zfs-attrs.nix
        inputs.sops-nix.nixosModules.sops
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/site/gatus.nix
        ../modules/site/gatus-heartbeats.nix
        ../modules/site/gatus-heartbeats-onepassword.nix
        ../hosts/mali/zrepl-receiver-reconcile.nix
        ../hosts/mali/zrepl-metrics-tunnel.nix
        {
          options.repo.secrets = lib.mkOption { type = lib.types.attrs; };
          options.site.net = lib.mkOption { type = lib.types.attrs; };
        }
        {
          nixpkgs.pkgs = pkgs;
          networking.hostName = "mali";
          networking.nftables.enable = true;
          site.net.mgmt.hosts4 = {
            mali = [ "192.0.2.22" ];
            debord = [ "192.0.2.21" ];
          };
          repo.secrets.global.domain.home = "example.test";
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          modules.zfs.datasets.enable = true;
          modules.services.onepassword-systemd-credentials = {
            enable = true;
            bootstrapTokenFile = "/run/onepassword-connect-token";
            connectHosts = [ "https://192.0.2.22:9443" ];
            package = pkgs.writeShellScriptBin "op" "exit 1";
          };
          services.rsyncnet-zrepl-reconcile = reconcileConfig;
        }
      ];
    };
  validConfig = {
    enable = true;
    timer.enable = true;
    receiverHost = "receiver.example.invalid";
    identityReference = "op://test/mali-rsyncnet-reconciler/private key";
    knownHostsReference = "op://test/mali-rsyncnet-reconciler/known hosts";
  };
  evaluated = mkEvaluated validConfig;
  withTunnel = mkEvaluated (validConfig // { metricsTunnel.enable = true; });
  tunnel = withTunnel.config.systemd.services.rsyncnet-zrepl-metrics-tunnel;
  invalidHostEvaluation =
    builtins.tryEval
      (mkEvaluated (validConfig // { receiverHost = "bad host"; })).config.system.build.toplevel.drvPath;
  invalidReferenceEvaluation =
    builtins.tryEval
      (mkEvaluated (validConfig // { identityReference = "not-an-op-reference"; }))
      .config.system.build.toplevel.drvPath;
  provider = evaluated.config.modules.services.onepassword-systemd-credentials;
  service = evaluated.config.systemd.services.rsyncnet-zrepl-reconcile;
  timer = evaluated.config.systemd.timers.rsyncnet-zrepl-reconcile;
  unscheduled = mkEvaluated (validConfig // { timer.enable = false; });
  unscheduledTimer = unscheduled.config.systemd.timers.rsyncnet-zrepl-reconcile;
  inherit (service) serviceConfig;
  stateDataset =
    evaluated.config.modules.zfs.datasets.properties."rpool2/encrypted/safe/svc/zrepl-reconcile";
  stateDirectory = "${
    if serviceConfig.DynamicUser or false then "/var/lib/private" else "/var/lib"
  }/${serviceConfig.StateDirectory}";
in
assert !(evaluated.config.systemd.services ? rsyncnet-zrepl-metrics-tunnel);
assert lib.hasInfix "192.0.2.22:9812:127.0.0.1:9811" tunnel.serviceConfig.ExecStart;
assert
  withTunnel.config.modules.services.onepassword-systemd-credentials.consumers.rsyncnet-zrepl-metrics-tunnel
  == {
    identity = validConfig.identityReference;
    known-hosts = validConfig.knownHostsReference;
  };
assert lib.hasInfix "ip saddr 192.0.2.21 ip daddr 192.0.2.22 tcp dport 9812 accept"
  withTunnel.config.networking.firewall.extraInputRules;
assert !(builtins.elem 9812 withTunnel.config.networking.firewall.allowedTCPPorts);
assert !invalidHostEvaluation.success;
assert !invalidReferenceEvaluation.success;
assert service.unitConfig.RequiresMountsFor == [ stateDirectory ];
assert stateDataset.mountpoint == stateDirectory;
assert
  provider.consumers.rsyncnet-zrepl-reconcile == {
    identity = "op://test/mali-rsyncnet-reconciler/private key";
    gatus-token = "op://home-ops-prod/gatus/borgmatic_external_endpoint_token";
    known-hosts = "op://test/mali-rsyncnet-reconciler/known hosts";
  };
assert
  serviceConfig.LoadCredential == [
    "gatus-token:${provider.socketPath}"
    "identity:${provider.socketPath}"
    "known-hosts:${provider.socketPath}"
  ];
assert builtins.length evaluated.config.site.gatus.externalEndpoints == 1;
assert builtins.elem "onepassword-credential-provider.socket" service.requires;
assert builtins.elem "onepassword-credential-provider.socket" service.after;
assert builtins.elem "${pkgs.coreutils}/bin/test -s %d/identity" serviceConfig.ExecStartPre;
assert builtins.elem "${pkgs.coreutils}/bin/test -s %d/known-hosts" serviceConfig.ExecStartPre;
assert timer.wantedBy == [ "timers.target" ];
assert unscheduledTimer.wantedBy == [ ];
assert unscheduled.config.site.gatus.externalEndpoints == [ ];
pkgs.runCommand "mali-zrepl-reconcile-test"
  {
    nativeBuildInputs = [
      pkgs.bash
      pkgs.shellcheck
      pkgs.shfmt
    ];
  }
  ''
    bash -n ${../scripts/rsyncnet-zrepl-reconcile/reconcile.sh} ${../scripts/rsyncnet-zrepl-reconcile/tests/run.sh}
    shellcheck -x ${../scripts/rsyncnet-zrepl-reconcile/reconcile.sh} ${../scripts/rsyncnet-zrepl-reconcile/tests/run.sh}
    shfmt -d -i 2 -ci ${../scripts/rsyncnet-zrepl-reconcile/reconcile.sh} ${../scripts/rsyncnet-zrepl-reconcile/tests/run.sh}
    test -x ${serviceConfig.ExecStart}
    ${pkgs.bash}/bin/bash ${../.}/scripts/rsyncnet-zrepl-reconcile/tests/run.sh
    touch "$out"
  ''

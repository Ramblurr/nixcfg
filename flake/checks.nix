{ inputs, self, ... }:
let
  withVmDefaults =
    pkgs:
    pkgs
    // {
      testers = pkgs.testers // {
        runNixOSTest =
          test:
          pkgs.testers.runNixOSTest {
            imports = [
              test
              ../tests/lib/vm-defaults.nix
            ];
          };
      };
    };
  checksFor = pkgs: stablePkgs: {
    statix = pkgs.runCommand "check-statix" { nativeBuildInputs = [ pkgs.statix ]; } ''
      cd ${self}
      statix check --config ${./statix.toml} .
      touch "$out"
    '';
    deadnix = pkgs.runCommand "check-deadnix" { nativeBuildInputs = [ pkgs.deadnix ]; } ''
      deadnix --fail ${self}
      touch "$out"
    '';
    bb-module = import ../tests/bb-module.nix { inherit inputs pkgs; };
    bb-isolation = import ../tests/bb-isolation.nix { inherit inputs pkgs; };
    git-credential-cache = import ../tests/git-credential-cache.nix { inherit inputs pkgs; };
    neogrok = import ../tests/neogrok.nix { inherit pkgs; };
    motd = import ../tests/motd.nix { inherit inputs pkgs; };
    fdroid-publish = import ../tests/fdroid-publish.nix { inherit pkgs; };
    private-network-services-vm = import ../tests/private-network-services-vm.nix { inherit pkgs; };
    standalone-services-vm = import ../tests/standalone-services-vm.nix { inherit inputs pkgs; };
    ha-mqtt = import ../tests/ha-mqtt.nix { inherit inputs pkgs; };
    thunderbird-cli = import ../tests/thunderbird-cli.nix { inherit inputs pkgs; };
    musescore-mcp = import ../tests/musescore-mcp.nix { inherit inputs pkgs; };
    pi = import ../tests/pi.nix { inherit inputs pkgs; };
    llm-agents = import ../tests/llm-agents.nix { inherit inputs pkgs; };
    host-inventory = import ../tests/host-inventory.nix { inherit inputs pkgs; };
    peirce-boot = import ../tests/peirce-boot.nix { inherit inputs pkgs; };
    microvm-ssh = import ../tests/microvm-ssh.nix { inherit inputs pkgs; };
    microvm-macvtap-parent-vm = import ../tests/microvm-macvtap-parent-vm.nix { inherit inputs pkgs; };
    microvm-zvol-overlay = import ../tests/microvm-zvol-overlay.nix { inherit inputs pkgs; };
    microvm-self-deployed = import ../tests/microvm-self-deployed.nix { inherit inputs pkgs; };
    microvm-optional-secrets-vm = import ../tests/microvm-optional-secrets-vm.nix {
      inherit inputs pkgs;
    };
    moot-wright = import ../tests/moot-wright.nix { inherit inputs pkgs; };
    moot-wright-browser = import ../tests/moot-wright-browser.nix { inherit inputs pkgs; };
    moot-viewer-gate = import ../tests/moot-viewer-gate.nix { inherit pkgs; };
    moot-viewer-host = import ../tests/moot-viewer-host.nix { inherit inputs pkgs; };
    moot-builder = import ../tests/moot-builder.nix { inherit inputs pkgs; };
    moot-git-fronts-vm = import ../tests/moot-git-fronts-vm.nix { inherit pkgs; };
    moot-fronts-vm = import ../tests/moot-fronts-vm.nix { inherit inputs pkgs; };
    moot-peer-https-vm = import ../tests/moot-peer-https-vm.nix { inherit pkgs; };
    household-swamp-placement = import ../tests/household-swamp-placement.nix { inherit inputs pkgs; };
    ward-household-swamp-vm = import ../tests/ward-household-swamp-vm.nix { inherit inputs pkgs; };
    ward-swamp-routes-vm = import ../tests/ward-swamp-routes-vm.nix { inherit pkgs; };
    ward-kagi-admission-vm = import ../tests/ward-kagi-admission-vm.nix { inherit pkgs; };
    addams-ward-swamp-forwards-vm = import ../tests/addams-ward-swamp-forwards-vm.nix {
      inherit inputs pkgs;
    };
    immich-blob-retention = import ../tests/immich-blob-retention.nix { inherit pkgs; };
    immich-split = import ../tests/immich-split.nix { inherit pkgs; };
    immich-storage = import ../tests/immich-storage.nix { inherit pkgs; };
    borgmatic = import ../tests/borgmatic.nix { inherit inputs pkgs; };
    caddy-package = import ../tests/caddy-package.nix { inherit inputs pkgs; };
    firewall-vm = import ../tests/firewall-vm.nix { inherit pkgs; };
    gatus-heartbeats = import ../tests/gatus-heartbeats.nix { inherit inputs pkgs; };
    maintenance-heartbeats = import ../tests/maintenance-heartbeats.nix { inherit inputs pkgs; };
    home-ops-caddy = import ../tests/home-ops-caddy.nix { inherit inputs pkgs; };
    home-dl-qbittorrent = import ../tests/home-dl-qbittorrent.nix { inherit inputs pkgs; };
    home-dl-slskd = import ../tests/home-dl-slskd.nix { inherit inputs pkgs; };
    recyclarr-policy = import ../tests/recyclarr-policy.nix { inherit pkgs; };
    ts-egress = import ../tests/ts-egress.nix { inherit inputs pkgs; };
    ts-egress-connector-vm = import ../tests/ts-egress-connector-vm.nix { inherit pkgs; };
    ts-broker = import ../tests/ts-broker.nix { inherit inputs pkgs; };
    ts-broker-connectors-vm = import ../tests/ts-broker-connectors-vm.nix { inherit inputs pkgs; };
    site-net-source-routing = import ../tests/site-net-source-routing.nix { inherit inputs pkgs; };
    ntp-by-address = import ../tests/ntp-by-address.nix { inherit inputs pkgs; };
    ts-broker-contract = import ../tests/ts-broker-contract.nix { inherit pkgs; };
    onepassword-connect-heartbeat = import ../tests/onepassword-connect-heartbeat.nix { inherit pkgs; };
    onepassword-connect-cold-boot-vm = import ../tests/onepassword-connect-cold-boot-vm.nix {
      inherit inputs pkgs;
    };
    onepassword-systemd-credentials-vm = import ../tests/onepassword-systemd-credentials-vm.nix {
      inherit inputs pkgs;
    };
    outage-recovery-vm = import ../tests/outage-recovery-vm.nix { inherit inputs pkgs; };
    mali-garage = import ../tests/mali-garage.nix { inherit inputs pkgs; };
    mali-zrepl-retention = import ../tests/mali-zrepl-retention.nix { inherit inputs pkgs; };
    mali-homeassistant-backup-retention = import ../tests/mali-homeassistant-backup-retention.nix {
      inherit pkgs;
    };
    mali-zrepl-reconcile = import ../tests/mali-zrepl-reconcile.nix { inherit inputs pkgs; };
    zfs-activation-vm = import ../tests/zfs-activation-vm.nix { inherit pkgs; };
    debord-monitoring = import ../tests/debord-monitoring.nix { inherit inputs pkgs; };
    deploy-targets = import ../tests/deploy-targets.nix { inherit pkgs; };
    fleet-deploy = import ../tests/fleet-deploy.nix { inherit pkgs; };
    fleet-deploy-vm = import ../tests/fleet-deploy-vm.nix { inherit pkgs; };
    land = import ../tests/land.nix { inherit pkgs; };
    tower = import ../tests/tower.nix { inherit pkgs; };
    deploy-user = import ../tests/deploy-user.nix { inherit inputs pkgs; };
    userborn-persistence = import ../tests/userborn-persistence.nix { inherit pkgs; };
    userborn-persistence-stable = import ../tests/userborn-persistence.nix {
      pkgs = stablePkgs;
    };
    thinkpad1-wallet = import ../tests/thinkpad1-wallet.nix {
      inherit inputs;
      pkgs = stablePkgs;
    };
    thinkpad1-tpm-deploy = import ../tests/thinkpad1-tpm-deploy.nix {
      pkgs = stablePkgs;
    };
    garage-terranix = import ../tests/garage-terranix.nix { inherit inputs pkgs; };
    gatus-aggregation = import ../tests/gatus-aggregation.nix { inherit inputs pkgs; };
    hindsight-banks = import ../tests/hindsight-banks.nix { inherit pkgs; };
    james-haproxy-caddy-proxy-protocol = import ../tests/james-haproxy-caddy-proxy-protocol.nix {
      inherit pkgs;
    };
    james-caddy = import ../tests/james-caddy.nix { inherit inputs pkgs; };
    james-guide-acme = import ../tests/james-guide-acme.nix { inherit inputs pkgs; };
    swamp-hooks-ingress = import ../tests/swamp-hooks-ingress.nix { inherit inputs pkgs; };
    static-sites = import ../tests/static-sites.nix { inherit inputs pkgs; };
    james-webhook = import ../tests/james-webhook.nix { inherit inputs pkgs; };
    local-issues = import ../tests/local-issues.nix { inherit inputs pkgs; };
    opencloud-eval = import ../tests/opencloud-eval.nix { inherit inputs pkgs; };
    opencloud = import ../tests/opencloud.nix { inherit inputs pkgs; };
    paperless-gpt = pkgs.paperless-gpt.tests.unix-socket;
    musicbrainz = import ../tests/musicbrainz.nix { inherit inputs pkgs; };
    subwave = import ../tests/subwave.nix { inherit inputs pkgs; };
    subwave-analyzer = import ../tests/subwave-analyzer.nix { inherit inputs pkgs; };
  };
in
{
  perSystem =
    { pkgs, ... }:
    {
      checks = checksFor (withVmDefaults pkgs) (
        withVmDefaults inputs.nixpkgs-stable.legacyPackages.${pkgs.stdenv.hostPlatform.system}
      );
    };
}

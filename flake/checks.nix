{ inputs, self, ... }:
{
  perSystem =
    { pkgs, ... }:
    {
      checks = {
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
        inherit (pkgs) code-search-mcp harness-plugins-sync kagi-search;
        inherit (pkgs) fleet-explorer;
        motd-pkg = pkgs.motd;
        motd = import ../tests/motd.nix { inherit inputs pkgs; };
        code-search-mcp-vm = import ../tests/code-search-mcp-vm.nix { inherit pkgs; };
        kagi-search-vm = import ../tests/kagi-search-vm.nix { inherit pkgs; };
        dnsdist-switch-reload = import ../tests/dnsdist-switch-reload.nix { inherit pkgs; };
        ha-mqtt = import ../tests/ha-mqtt.nix { inherit inputs pkgs; };
        thunderbird-cli = import ../tests/thunderbird-cli.nix { inherit inputs pkgs; };
        pi = import ../tests/pi.nix { inherit inputs pkgs; };
        llm-agents = import ../tests/llm-agents.nix { inherit inputs pkgs; };
        host-inventory = import ../tests/host-inventory.nix { inherit inputs pkgs; };
        peirce-boot = import ../tests/peirce-boot.nix { inherit inputs pkgs; };
        immich-guest = import ../tests/immich-guest.nix { inherit inputs pkgs; };
        microvm-ssh = import ../tests/microvm-ssh.nix { inherit inputs pkgs; };
        microvm-macvtap-parent-vm = import ../tests/microvm-macvtap-parent-vm.nix { inherit inputs pkgs; };
        link-permanent-mac-vm = import ../tests/link-permanent-mac-vm.nix { inherit pkgs; };
        microvm-zvol-overlay = import ../tests/microvm-zvol-overlay.nix { inherit inputs pkgs; };
        microvm-self-deployed = import ../tests/microvm-self-deployed.nix { inherit inputs pkgs; };
        moot-wright = import ../tests/moot-wright.nix { inherit inputs pkgs; };
        moot-builder = import ../tests/moot-builder.nix { inherit inputs pkgs; };
        moot-lan-fronts = import ../tests/moot-lan-fronts.nix { inherit pkgs; };
        moot-ha = import ../tests/moot-ha.nix { inherit pkgs; };
        moot-ci = import ../tests/moot-ci.nix { inherit pkgs; };
        immich-machine-learning = import ../tests/immich-machine-learning.nix { inherit inputs pkgs; };
        immich-ml-proxy = import ../tests/immich-ml-proxy.nix { inherit pkgs; };
        immich-blob-retention = import ../tests/immich-blob-retention.nix { inherit pkgs; };
        immich-worker = import ../tests/immich-worker.nix { inherit inputs pkgs; };
        immich-split = import ../tests/immich-split.nix { inherit pkgs; };
        immich-storage = import ../tests/immich-storage.nix { inherit pkgs; };
        atuin-postgresql = import ../tests/atuin-postgresql.nix { inherit inputs pkgs; };
        borgmatic = import ../tests/borgmatic.nix { inherit inputs pkgs; };
        caddy-package = import ../tests/caddy-package.nix { inherit inputs pkgs; };
        calibre = import ../tests/calibre.nix { inherit inputs pkgs; };
        database-zfs-readiness = import ../tests/database-zfs-readiness.nix { inherit inputs pkgs; };
        databasus = import ../tests/databasus.nix { inherit inputs pkgs; };
        databasus-vm = import ../tests/databasus-vm.nix { inherit pkgs; };
        firewall = import ../tests/firewall.nix { inherit inputs pkgs; };
        firewall-vm = import ../tests/firewall-vm.nix { inherit pkgs; };
        git-archive = import ../tests/git-archive.nix { inherit inputs pkgs; };
        gatus-heartbeats = import ../tests/gatus-heartbeats.nix { inherit inputs pkgs; };
        gatus-heartbeats-vm = import ../tests/gatus-heartbeats-vm.nix { inherit inputs pkgs; };
        maintenance-heartbeats = import ../tests/maintenance-heartbeats.nix { inherit inputs pkgs; };
        grafana-zfs-readiness = import ../tests/grafana-zfs-readiness.nix { inherit inputs pkgs; };
        home-ops-caddy = import ../tests/home-ops-caddy.nix { inherit inputs pkgs; };
        home-dl-qbittorrent = import ../tests/home-dl-qbittorrent.nix { inherit inputs pkgs; };
        home-dl-slskd = import ../tests/home-dl-slskd.nix { inherit inputs pkgs; };
        home-dl-zfs-readiness = import ../tests/home-dl-zfs-readiness.nix { inherit inputs pkgs; };
        recyclarr-policy = import ../tests/recyclarr-policy.nix { inherit pkgs; };
        ts-egress = import ../tests/ts-egress.nix { inherit inputs pkgs; };
        ts-broker = import ../tests/ts-broker.nix { inherit pkgs; };
        site-net-source-routing = import ../tests/site-net-source-routing.nix { inherit inputs pkgs; };
        ntp-by-address = import ../tests/ntp-by-address.nix { inherit inputs pkgs; };
        ts-broker-contract = import ../tests/ts-broker-contract.nix { inherit pkgs; };
        cliproxy-api-service = import ../tests/cliproxy-api-service.nix { inherit inputs pkgs; };
        ward-guest = import ../tests/ward-guest.nix { inherit inputs pkgs; };
        systemd-netns-private-egress = import ../tests/systemd-netns-private-egress.nix {
          inherit inputs pkgs;
        };
        invoiceninja = import ../tests/invoiceninja.nix { inherit inputs pkgs; };
        davis-onepassword-credentials = import ../tests/davis-onepassword-credentials.nix {
          inherit inputs pkgs;
        };
        matrix-postgres-incremental = import ../tests/matrix-postgres-incremental.nix {
          inherit inputs pkgs;
        };
        nixbot-postgresql-backup = import ../tests/nixbot-postgresql-backup.nix {
          inherit inputs pkgs;
        };
        onepassword-connect-availability = import ../tests/onepassword-connect-availability.nix {
          inherit inputs pkgs;
        };
        onepassword-connect-cold-boot-vm = import ../tests/onepassword-connect-cold-boot-vm.nix {
          inherit inputs pkgs;
        };
        onepassword-systemd-credentials = import ../tests/onepassword-systemd-credentials.nix {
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
        mali-zrepl-reconcile-vm = import ../tests/mali-zrepl-reconcile-vm.nix { inherit pkgs; };
        zrepl-outage-continuity = import ../tests/zrepl-outage-continuity.nix { inherit pkgs; };
        zfs-datasets = import ../tests/zfs-datasets.nix { inherit inputs pkgs; };
        zfs-activation-vm = import ../tests/zfs-activation-vm.nix { inherit pkgs; };
        common-server = import ../tests/common-server.nix { inherit inputs pkgs; };
        debord-monitoring = import ../tests/debord-monitoring.nix { inherit inputs pkgs; };
        guest-wrappers = import ../tests/guest-wrappers.nix { inherit pkgs; };
        deploy = import ../tests/deploy.nix {
          inherit pkgs;
          inherit (pkgs) deploy;
        };
        deploy-detached-vm = import ../tests/deploy-detached-vm.nix {
          inherit pkgs;
          inherit (pkgs) deploy;
        };
        deploy-user = import ../tests/deploy-user.nix { inherit inputs pkgs; };
        userborn-persistence = import ../tests/userborn-persistence.nix { inherit pkgs; };
        userborn-persistence-stable = import ../tests/userborn-persistence.nix {
          pkgs = inputs.nixpkgs-stable.legacyPackages.${pkgs.stdenv.hostPlatform.system};
        };
        thinkpad1-wallet = import ../tests/thinkpad1-wallet.nix {
          inherit inputs;
          pkgs = inputs.nixpkgs-stable.legacyPackages.${pkgs.stdenv.hostPlatform.system};
        };
        thinkpad1-tpm-deploy = import ../tests/thinkpad1-tpm-deploy.nix {
          pkgs = inputs.nixpkgs-stable.legacyPackages.${pkgs.stdenv.hostPlatform.system};
          alternateSystemd = inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system}.systemd;
        };
        garage-terranix = import ../tests/garage-terranix.nix { inherit inputs pkgs; };
        gatus-aggregation = import ../tests/gatus-aggregation.nix { inherit inputs pkgs; };
        hindsight = import ../tests/hindsight.nix {
          inherit inputs pkgs;
        };
        hindsight-banks = import ../tests/hindsight-banks.nix { inherit pkgs; };
        james-haproxy-caddy-proxy-protocol = import ../tests/james-haproxy-caddy-proxy-protocol.nix {
          inherit pkgs;
        };
        james-caddy = import ../tests/james-caddy.nix { inherit inputs pkgs; };
        james-guide-acme = import ../tests/james-guide-acme.nix { inherit inputs pkgs; };
        static-sites = import ../tests/static-sites.nix { inherit inputs pkgs; };
        static-sites-vm = import ../tests/static-sites-vm.nix { inherit inputs pkgs; };
        james-crowdsec = import ../tests/james-crowdsec.nix { inherit inputs pkgs; };
        james-pocket-id = import ../tests/james-pocket-id.nix { inherit inputs pkgs; };
        james-webhook = import ../tests/james-webhook.nix { inherit inputs pkgs; };
        local-issues = import ../tests/local-issues.nix { inherit inputs pkgs; };
        ocis = import ../tests/ocis.nix { inherit inputs pkgs; };
        opencloud-eval = import ../tests/opencloud-eval.nix { inherit inputs pkgs; };
        opencloud = import ../tests/opencloud.nix { inherit inputs pkgs; };
        paperless = import ../tests/paperless.nix { inherit inputs pkgs; };
        paperless-gpt = pkgs.paperless-gpt.tests.unix-socket;
        roon-server = import ../tests/roon-server.nix { inherit inputs pkgs; };
        navidrome = import ../tests/navidrome.nix { inherit inputs pkgs; };
        musicbrainz = import ../tests/musicbrainz.nix { inherit inputs pkgs; };
        subwave = import ../tests/subwave.nix { inherit inputs pkgs; };
        subwave-analyzer = import ../tests/subwave-analyzer.nix { inherit inputs pkgs; };
        linux-voice-assistant = import ../tests/linux-voice-assistant.nix {
          inherit inputs pkgs;
        };
        linux-voice-assistant-output-only = import ../tests/linux-voice-assistant-output-only.nix {
          inherit inputs pkgs;
        };
      };
    };
}

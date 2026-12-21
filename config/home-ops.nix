{
  pkgs,
  config,
  lib,
  ...
}:
#
# This module is highly specific to my needs, so be careful using it.
# It exists so that I can enable/disable services easily across my various servers.
# The idea is if I want to move service foo to host A, I can just enable it with one flag and it will be deployed
# (of course I'd have to migrate the data, but that's easy enough with zfs send recv)
let
  inherit (config.modules.users.primaryUser) username;
  inherit (config.repo.secrets) home-ops;
  cfg = config.home-ops;
  nodeSettings = config.repo.secrets.global.nodes.${config.networking.hostName};
  privateRemoteIPs = [
    config.site.net.prim.subnet4
    config.site.net.mgmt.subnet4
    "100.64.0.0/10"
  ];
in
{
  options.home-ops = {
    enable = lib.mkEnableOption "My modular multi-host Home Ops setup";
    postgresql.enable = lib.mkEnableOption "Postgresql";
    mariadb = {
      enable = lib.mkEnableOption "MariaDB";
    };
    hypervisor = {
      enable = lib.mkEnableOption "libvirt Hypervisor";
    };
    containers = {
      enable = lib.mkEnableOption "OCI containers";
    };
    dns.resolveTailnet = lib.mkEnableOption "forwarding the host's own tailnet-name queries (loopback clients only) from dnsdist to Tailscale's 100.100.100.100 resolver";

    apps = {
      davis.enable = lib.mkEnableOption "Davis, carddav and caldav server";
      invoiceninja.enable = lib.mkEnableOption "Invoice Ninja";
      paperless.enable = lib.mkEnableOption "Paperless";
      ocis-work.enable = lib.mkEnableOption "oCIS Work";
      ocis-home.enable = lib.mkEnableOption "oCIS Home";
      jellyfin.enable = lib.mkEnableOption "Jellyfin";
      tautulli.enable = lib.mkEnableOption "Tautulli";
      home-dl.enable = lib.mkEnableOption "Home *arr";
      hindsight.enable = lib.mkEnableOption "Hindsight agent memory";
      musicbrainz.enable = lib.mkEnableOption "MusicBrainz mirror";
      calibre.enable = lib.mkEnableOption "Calibre";
      koreader-sync.enable = lib.mkEnableOption "Koreader-Sync";
      calibre-web.enable = lib.mkEnableOption "Calibre Web";
      bookorbit.enable = lib.mkEnableOption "BookOrbit";
      roon-server.enable = lib.mkEnableOption "Roon Server";
      archivebox.enable = lib.mkEnableOption "Archivebox";
      matrix-synapse.enable = lib.mkEnableOption "Matrix-Synapse";
      influxdb.enable = lib.mkEnableOption "Influxdb";
      git-archive.enable = lib.mkEnableOption "Git-Archive";
      forgejo.enable = lib.mkEnableOption "Forgejo";
      actual-server.enable = lib.mkEnableOption "Actual Budget Server";
      atuin-sync.enable = lib.mkEnableOption "Atuin Sync Server";
      soju.enable = lib.mkEnableOption "Soju IRC bouncer";
      snowflake-proxy.enable = lib.mkEnableOption "snowflake proxy";
      my-y2r.enable = lib.mkEnableOption "my-y2r";
      audiobookshelf.enable = lib.mkEnableOption "audiobookshelf";
      filebrowser-quantum.enable = lib.mkEnableOption "FileBrowser Quantum";
      tubearchivist.enable = lib.mkEnableOption "tubearchivist";
      stirling-pdf.enable = lib.mkEnableOption "Stirling PDF";
      navidrome.enable = lib.mkEnableOption "Navidrome";
      subwave.enable = lib.mkEnableOption "SUB/WAVE";
      kagi-search.enable = lib.mkEnableOption "kagi-search";
      fdroid-repo.enable = lib.mkEnableOption "private F-Droid repository";
    };
  };

  imports = [
    ./zrepl.nix
    ./dnsdist-local-resolver.nix
  ];
  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !(cfg.apps.ocis-work.enable && cfg.apps.ocis-home.enable);
        message = "OCIS Work and OCIS Home cannot be enabled at the same time on the same host";
      }
      {
        assertion = !cfg.dns.resolveTailnet || config.modules.vpn.tailscale.enable;
        message = "home-ops.dns.resolveTailnet requires modules.vpn.tailscale.enable.";
      }
    ];

    ###########
    ## Basic ##
    ###########
    home.nix-lan-cache.enable = true;
    time.timeZone = "Europe/Berlin";
    sops.age.sshKeyPaths = [ "/persist/etc/ssh/ssh_host_ed25519_key" ];
    documentation.nixos.enable = false;
    documentation.doc.enable = false;
    boot.kernel.sysctl = {
      "fs.inotify.max_queued_events" = 65536;
      "fs.inotify.max_user_watches" = 524288;
      "fs.inotify.max_user_instances" = 8192;
    };

    ############################
    ## My Custom Base Modules ##
    ############################
    modules = {
      shell = {
        htop.enable = true;
        tmux.enable = true;
        zsh.enable = true;
      };
      services = {
        sshd.enable = true;
      };
      editors = {
        vim.enable = true;
      };
      impermanence.enable = true;
      boot.zfs = {
        enable = true;
        encrypted = true;
        rootPool = "rpool";
        scrubPools = [ "rpool" ];
        extraPools = [ "tank" ];
        autoSnapshot.enable = false;
        usePlymouth = false;
      };
      zfs.datasets.enable = true;
      server = {
        smtp-external-relay.enable = true;
      };
      # vpn.tailscale.enable = true;
      firewall.enable = true;
      security.default.enable = true;
      users.enable = true;
      users.headless.enable = true;
      users.primaryUser.extraGroups = [
        "libvirtd"
        "audio"
        "wheel"
        "media"
      ];
    };

    environment.interactiveShellInit = ''
      # raise some awareness towards failed services
      systemctl --no-pager --failed || true
    '';

    environment.systemPackages = with pkgs; [
      bandwhich
      fd
      jq
      htop
      isd
      lshw
      ncdu
      python3
      rclone
      ripgrep
      smartmontools
      tcpdump
      vifm
      yq-go
      restic
    ];

    #
    # Supporting services
    #
    services.rpcbind.enable = true;
    home-ops.zrepl.enable = true;

    modules.telemetry = {
      prometheus-zfs-exporter.enable = true;
      prometheus-smartctl-exporter.enable = true;
      smartd.enable = true;
      prometheus-node-exporter.enable = true;
    };

    networking.firewall.allowedUDPPorts = [
      53 # dns
      67 # dhcp for microvms
    ];
    networking.firewall.allowedTCPPorts = [
      53
    ];

    modules.server.virtd-host = lib.mkIf cfg.hypervisor.enable {
      enable = true;
      storage.zfs.enable = true;
      net.prim.enable = true;
    };
    modules.services.podman.enable = cfg.containers.enable;

    modules.services.postgresql = lib.mkIf cfg.postgresql.enable {
      enable = true;
      package = pkgs.postgresql_18;
      pgDataDir = "/var/lib/postgresql/18";
      physicalBackup.enable = true;
    };
    modules.services.mariadb = lib.mkIf cfg.mariadb.enable {
      enable = true;
      package = pkgs.mariadb_114;
    };
    modules.services.caddy = {
      auth.issuerURL = "https://id.${home-ops.homeDomain}";
    };

    ######################
    # Impermanence Setup #
    ######################
    environment.persistence."/persist" = {
      hideMounts = true;
      directories = [
        "/var/lib/nixos"
        "/var/lib/systemd/coredump"
      ];
      files = [ ];
    };

    systemd.tmpfiles.rules = [
      "d /persist/home/${username} 700 ${username} ${username}"
      "d /persist/home/${username}/.config 0775 ${username} ${username}  -"
      "d /persist/home/${username}/.local 755 ${username} ${username}"
      "d /persist/home/${username}/.local/state 755 ${username} ${username}"
      "d /persist/home/${username}/.local/state/zsh 755 ${username} ${username}"
    ];

    ################
    ## Networking ##
    ################
    networking.usePredictableInterfaceNames = true;
    networking.firewall.allowPing = true;
    networking.nameservers = [ "127.0.0.1" ];
    services.resolved.enable = lib.mkForce false;
    environment.etc."resolv-external.conf" = {
      mode = "0644";
      text = ''
        nameserver ${lib.my.cidrToIp (nodeSettings.mgmtCIDR or nodeSettings.primCIDR)}
      '';
    };
    services.dnsdist = {
      enable = true;
      extraConfig =
        let
          transformDomainToRegex =
            domain:
            let
              escapedDomain = lib.replaceStrings [ "." ] [ "\\\\." ] domain;
            in
            "(^|\\\\.)${escapedDomain}$";
        in
        ''
          -- disable security status polling via DNS
          setSecurityPollSuffix("")

          -- udp/tcp dns listening
          setLocal("127.0.0.1:53", {})
          ${lib.optionalString (nodeSettings ? mgmtCIDR) ''
            addLocal("${lib.my.cidrToIp nodeSettings.mgmtCIDR}:53", {})
          ''}
          addLocal("${lib.my.cidrToIp nodeSettings.primCIDR}:53", {})

          -- Local LAN
          newServer({
            address = "${lib.elemAt config.repo.secrets.global.nameservers 0}",
            pool = "local",
            healthCheckMode = "lazy",
            checkInterval = 60,
            maxCheckFailures = 3,
            lazyHealthCheckFailedInterval = 30,
            rise = 2,
            lazyHealthCheckThreshold = 30,
            lazyHealthCheckSampleSize = 100,
            lazyHealthCheckMinSampleCount = 10,
            lazyHealthCheckMode = 'TimeoutOnly',
            useClientSubnet = true
          })
          newServer({
            address = "${lib.elemAt config.repo.secrets.global.nameservers 1}",
            pool = "local",
            healthCheckMode = "lazy",
            checkInterval = 60,
            maxCheckFailures = 3,
            lazyHealthCheckFailedInterval = 30,
            rise = 2,
            lazyHealthCheckThreshold = 30,
            lazyHealthCheckSampleSize = 100,
            lazyHealthCheckMinSampleCount = 10,
            lazyHealthCheckMode = 'TimeoutOnly',
            useClientSubnet = true
          })

          ${lib.optionalString cfg.dns.resolveTailnet ''
            -- Tailscale MagicDNS
            newServer({
              address = "100.100.100.100",
              pool = "tailnet",
              healthCheckMode = "up"
            })
          ''}
          -- CloudFlare DNS over TLS
          newServer({
            address = "1.1.1.1:853",
            tls = "openssl",
            subjectName = "cloudflare-dns.com",
            validateCertificates = true,
            checkInterval = 60,
            checkTimeout = 2000,
            pool = "cloudflare"
          })
          newServer({
            address = "1.0.0.1:853",
            tls = "openssl",
            subjectName = "cloudflare-dns.com",
            validateCertificates = true,
            checkInterval = 60,
            checkTimeout = 2000,
            pool = "cloudflare"
          })

          -- Enable caching
          pc = newPacketCache(500000, {
            maxTTL = 3600,
            minTTL = 0,
            temporaryFailureTTL = 60,
            staleTTL = 60,
            dontAge = false
          })
          getPool(""):setCache(pc)


          -- Request logging, uncomment to log DNS requests/responses to stdout
          --addAction(AllRule(), LogAction("", false, false, true, false, false))
          --addResponseAction(AllRule(), LogResponseAction("", false, true, false, false))

          -- Routing rules

          addAction(RegexRule('${transformDomainToRegex home-ops.homeDomain}'), PoolAction('local'))
          addAction(RegexRule('${transformDomainToRegex home-ops.workDomain}'), PoolAction('local'))
          ${lib.optionalString cfg.dns.resolveTailnet "addAction(AndRule({RegexRule('${transformDomainToRegex config.repo.secrets.global.domain.tailnet}'), NetmaskGroupRule('127.0.0.0/8')}), PoolAction('tailnet'))"}
          addAction('1.10.in-addr.arpa', PoolAction('local'))
          addAction(AllRule(), PoolAction("cloudflare"))
        '';
    };

    ########################
    # Application Services #
    ########################

    # shared media user/group
    users.users.${home-ops.users.media.name} = {
      inherit (home-ops.users.media) name;
      inherit (home-ops.users.media) uid;
      group = home-ops.groups.media.name;
      isSystemUser = true;
    };
    users.groups.${home-ops.groups.media.name} = {
      inherit (home-ops.groups.media) gid;
    };

    modules.services.git-archive = lib.mkIf cfg.apps.git-archive.enable { enable = true; };

    modules.services.davis = lib.mkIf cfg.apps.davis.enable {
      enable = true;
      domain = "dav.${home-ops.homeDomain}";
    };

    modules.services.invoiceninja = lib.mkIf cfg.apps.invoiceninja.enable {
      enable = true;
      domain = "clients.${home-ops.workDomain}";
      user = home-ops.users.invoiceninja2;
      group = home-ops.groups.invoiceninja2;
      ports.http = home-ops.ports.invoiceninja;
      subnet = home-ops.subnets.invoiceninja2;
    };

    modules.services.paperless = lib.mkIf cfg.apps.paperless.enable {
      enable = true;
      domain = "paperless.${home-ops.homeDomain}";
      ports.http = home-ops.ports.paperless-http;
      user = home-ops.users.paperless;
      group = home-ops.groups.paperless;
      nfsShare = "tank2/services/paperless";
    };

    modules.services.jellyfin = lib.mkIf cfg.apps.jellyfin.enable {
      enable = true;
      domain = "jelly.${home-ops.homeDomain}";
      user = home-ops.users.jellyfin;
      group = home-ops.groups.jellyfin;
      nfsShare = "tank2/media";
    };

    modules.services.audiobookshelf = lib.mkIf cfg.apps.audiobookshelf.enable {
      enable = true;
      domain = "audiobookshelf.${home-ops.homeDomain}";
      user = home-ops.users.audiobookshelf;
      group = home-ops.groups.audiobookshelf;
      nfsShare = "tank2/media";
      ports.http = home-ops.ports.audiobookshelf;
    };

    modules.services.navidrome = lib.mkIf cfg.apps.navidrome.enable {
      enable = true;
      domain = "navidrome.${home-ops.homeDomain}";
      allowedRemoteIPs = privateRemoteIPs;
      ports.http = home-ops.ports.navidrome;
      nfsShare = "tank2/media";
      user = { inherit (home-ops.users.navidrome) name uid; };
      group = { inherit (home-ops.groups.navidrome) name gid; };
    };

    modules.services.subwave = lib.mkIf cfg.apps.subwave.enable {
      enable = true;
      domain = "radio.${home-ops.homeDomain}";
      allowedRemoteIPs = privateRemoteIPs;
      ports = home-ops.ports.subwave;
      mediaNfsShare = "tank2/media";
      navidromeUrl = lib.mkDefault "http://host.containers.internal:${toString home-ops.ports.navidrome}";
      user = { inherit (home-ops.users.subwave) name uid; };
      group = { inherit (home-ops.groups.subwave) name gid; };
    };

    modules.services.fdroid-repo = lib.mkIf cfg.apps.fdroid-repo.enable {
      enable = true;
      domain = "fdroid.${home-ops.homeDomain}";
      allowedRemoteIPs = privateRemoteIPs;
      owner = config.modules.users.primaryUser.username;
    };

    modules.services.kagi-search = lib.mkIf cfg.apps.kagi-search.enable {
      enable = true;
      domain = "search.${home-ops.homeDomain}";
      allowedRemoteIPs = privateRemoteIPs;
      llm.url = "https://moot-llm.${config.repo.secrets.global.domain.tailnet}/v1";
      llm.model = "gpt-6-luna";
      secrets = {
        kagiApiKey = "op://home-ops-prod/kagi-search/api-key";
        serviceToken = "op://home-ops-prod/kagi-search/service-token";
      };
    };

    modules.services.filebrowser-quantum = lib.mkIf cfg.apps.filebrowser-quantum.enable {
      enable = true;
      domain = "files.${home-ops.homeDomain}";
      user = home-ops.users.media;
      group = home-ops.groups.media;
      ports.http = home-ops.ports.filebrowser-quantum;
      sources = [
        {
          name = "Downloads";
          path = "/mnt/downloads";
        }
        {
          name = "Media";
          path = "/mnt/mali/tank2/media";
        }
      ];
    };

    modules.services.tautulli = lib.mkIf cfg.apps.tautulli.enable {
      enable = true;
      domain = "tautulli.${home-ops.homeDomain}";
      user = home-ops.users.tautulli;
      ports.http = home-ops.ports.tautulli-http;
    };

    modules.services.home-dl = lib.mkIf cfg.apps.home-dl.enable {
      enable = true;
      baseDomain = home-ops.homeDomain;
      ports = home-ops.ports.home-dl;
      mediaNfsShare = "tank2/media";
      subnet = home-ops.subnets.home-dl;
    };

    modules.services.hindsight = lib.mkIf cfg.apps.hindsight.enable {
      enable = true;
      domain = "hindsight.${home-ops.homeDomain}";
      acmeHost = home-ops.homeDomain;
    };

    modules.services.musicbrainz = lib.mkIf cfg.apps.musicbrainz.enable {
      enable = true;
      domain = "musicbrainz.${home-ops.homeDomain}";
      allowedRemoteIPs = privateRemoteIPs;
      replicationToken = "op://home-ops-prod/musicbrainz/credential";
    };

    modules.services.calibre = lib.mkIf cfg.apps.calibre.enable {
      enable = true;
      domain.gui = "calibre.${home-ops.homeDomain}";
      domain.server = "calibre-server.${home-ops.homeDomain}";
      ports.gui = home-ops.ports.calibre-gui;
      ports.server = home-ops.ports.calibre-server;
      mediaNfsShare = "tank2/media";
    };

    modules.services.koreader-sync = lib.mkIf cfg.apps.koreader-sync.enable {
      enable = true;
      domain = "koreader.${home-ops.homeDomain}";
      ports.http = home-ops.ports.koreader-sync;
    };
    modules.services.calibre-web = lib.mkIf cfg.apps.calibre-web.enable {
      enable = true;
      domain = "books.${home-ops.homeDomain}";
      domainKobo = "books-kobo.${home-ops.homeDomain}";
      ports.http = home-ops.ports.calibre-web;
      mediaNfsShare = "tank2/media";
      user = home-ops.users.books;
      group = home-ops.groups.books;
    };

    modules.services.bookorbit = lib.mkIf cfg.apps.bookorbit.enable {
      enable = true;
      disableLocalAuth = true;
      domain = "books.${home-ops.homeDomain}";
      ports.http = 3082;
      mediaNfsShare = "tank2/media";
    };

    #modules.services.archivebox = lib.mkIf cfg.apps.archivebox.enable {
    #  enable = true;
    #  domain = "archive.${home-ops.homeDomain}";
    #  ports.http = home-ops.ports.archivebox;
    #  user = home-ops.users.archivebox;
    #  group = home-ops.groups.archivebox;

    modules.services.influxdb = lib.mkIf cfg.apps.influxdb.enable {
      enable = true;
      domain = "influxdb.${home-ops.homeDomain}";
      ports.http = home-ops.ports.influxdb;
    };

    modules.services.matrix-synapse = lib.mkIf cfg.apps.matrix-synapse.enable {
      enable = true;
      domain = "matrix.${home-ops.workDomain}";
      serverName = home-ops.workDomain;
      ports.http = home-ops.ports.matrix-synapse;
      user = home-ops.users.matrix-synapse;
      group = home-ops.groups.matrix-synapse;
      bridgesGroup = home-ops.groups.matrix-bridges;
      ketesa.enable = true;
      bridges.discord = {
        enable = true;
        user = home-ops.users.mautrix-discord;
        group = home-ops.groups.mautrix-discord;
        ports.http = home-ops.ports.mautrix-discord;
      };
      bridges.irc = {
        enable = true;
      };
    };

    modules.services.roon-server = lib.mkIf cfg.apps.roon-server.enable { enable = true; };

    modules.services.ocis =
      if cfg.apps.ocis-work.enable then
        {
          enable = true;
          domain = "data.${home-ops.workDomain}";
          ports.http = home-ops.ports.ocis-http;
          user = home-ops.users.ocis-work;
          group = home-ops.groups.ocis-work;
          cspYaml = home-ops.ocis-work-csp;
          oidc = {
            issuer = "https://id.${home-ops.workDomain}";
            clientId = "work-ocis";
            scopes = [
              "openid"
              "profile"
              "email"
              "groups"
            ];
            autoProvisionAccounts = false;
            userOidcClaim = "preferred_username";
            userCs3Claim = "username";
            roleAssignmentDriver = "default";
            rewriteWellKnown = true;
            accessTokenVerifyMethod = "jwt";
          };
          nfsShare = "tank2/services/work-ocis2";
          subnet = home-ops.subnets.ocis-work;
        }
      else if cfg.apps.ocis-home.enable then
        {
          enable = true;
          domain = "drive.${home-ops.homeDomain}";
          ports.http = home-ops.ports.ocis-http;
          user = home-ops.users.ocis-home;
          group = home-ops.groups.ocis-home;
          oidc = {
            issuer = "https://id.${home-ops.homeDomain}";
            clientId = "home-ocis";
          };
          nfsShare = "tank2/services/home-ocis2";
          subnet = home-ops.subnets.ocis-home;
        }
      else
        { };

    modules.services.forgejo = lib.mkIf cfg.apps.forgejo.enable {
      enable = true;
      domain = "git.${home-ops.homeDomain}";
      appName = "Cozy Code Cabin";
      user = home-ops.users.forgejo;
      group = home-ops.groups.forgejo;
    };

    modules.services.actual-server = lib.mkIf cfg.apps.actual-server.enable {
      enable = true;
      domain = "budget.${home-ops.homeDomain}";
      ports.http = home-ops.ports.actual-server;
    };
    modules.services.atuin-sync = lib.mkIf cfg.apps.atuin-sync.enable {
      enable = true;
      domain = "atuin.${home-ops.homeDomain}";
      ports.http = home-ops.ports.atuin-sync;
    };
    modules.services.soju = lib.mkIf cfg.apps.soju.enable {
      enable = true;
      domain = "irc.${home-ops.homeDomain}";
      ports.irc = home-ops.ports.soju-irc;
    };
    services.snowflake-proxy = lib.mkIf cfg.apps.snowflake-proxy.enable {
      enable = true;
      capacity = 50;
    };
    modules.services.my-y2r = lib.mkIf cfg.apps.my-y2r.enable {
      enable = true;
      domain = "y2pod.${home-ops.homeDomain}";
    };

    modules.services.stirling-pdf = lib.mkIf cfg.apps.stirling-pdf.enable {
      enable = true;
      domain = "pdf.${home-ops.homeDomain}";
      ports.http = home-ops.ports.stirling-pdf;
    };

    modules.services.tubearchivist = lib.mkIf cfg.apps.tubearchivist.enable {
      enable = true;
      domain = "tube.${home-ops.homeDomain}";
      port = home-ops.ports.tubearchivist;
      mediaNfsShare = "tank2/media/youtube";
      user = home-ops.users.tubearchivist;
      group = home-ops.groups.tubearchivist;
    };
  };
}

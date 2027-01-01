{
  config,
  pkgs,
  lib,
  inputs,
  actual-nixpkgs,
  ...
}:
let
  inherit (config.repo.secrets.global) domain lanVpnGateway;
  serviceAddress = builtins.head config.site.net.svc.hosts4.${config.networking.hostName};
  deweyServiceAddress = builtins.head config.site.net.svc.hosts4.dewey;
  debordServiceAddress = builtins.head config.site.net.svc.hosts4.debord;
  inherit (config.modules.users.primaryUser) username;
  credentialDir = "/run/user/${toString config.users.users.${username}.uid}/onepassword";
  credentialUnit = "onepassword-credentials.service";
  gitForgeTokens = {
    "git.bitflip.ai" = {
      username = "ramblurr";
      reference = "op://home-ops-prod/git.bitflip.ai/credential";
    };
    "git.${domain.home}" = {
      username = "ramblurr";
      reference = "op://home-ops-prod/git.${domain.home}/credential";
    };
    "git.${domain.work}" = {
      username = "casey";
      reference = "op://LLM/nwmo6e3i5gmwdjf7o5odi3g3em/credential";
    };
  };
  gitTokenFile = host: "${credentialDir}/git-token-${host}";
  gitCredentialHelper =
    host: forge:
    pkgs.writeShellScript "git-credential-${host}" ''
      [ "$1" = get ] && [ -r ${gitTokenFile host} ] || exit 0
      printf 'username=%s\npassword=%s\n' ${forge.username} "$(< ${gitTokenFile host})"
    '';
in
{
  imports = [
    inputs.microvm.nixosModules.host
    inputs.nixos-hardware.nixosModules.common-cpu-amd
    inputs.nixos-hardware.nixosModules.common-cpu-amd-pstate
    inputs.nix-gaming.nixosModules.pipewireLowLatency
    ../../config
    ../../config/workstation-impermanence.nix
    ./hardware-configuration.nix
    ./networking.nix
    ./wireplumber.nix
    ./syncthing.nix
    ./roon-bridge.nix
    ./libvirt.nix
    ./gaming.nix
    ../../modules/site-net
    #./microvm-host-opts.nix
    ./microvm-host.nix
    #./arm.nix
    ./llm.nix
    #./signal-t3-bridge.nix
    ./tower.nix
    ./swamp-hooks.nix
  ];

  assertions = [
    {
      assertion = config.systemd.network.networks."30-prim".networkConfig.DHCP == "ipv4";
      message = "Quine primary networking must retain DHCP so its reserved address includes the default route.";
    }
  ];

  users.users.${username}.linger = true;

  # Upstream user@.service delegates cpu/memory/pids but not cpuset. Without it,
  # benchmark scopes accept AllowedCPUs yet still run on every CPU. Delegate at
  # the user-manager boundary so agents can pin benchmarks with cpuset for
  # reliable measurements.
  systemd.services."user@${toString config.modules.users.primaryUser.uid}" = {
    overrideStrategy = "asDropin";
    restartIfChanged = false;
    serviceConfig.Delegate = "cpu cpuset memory pids";
  };

  system.stateVersion = "23.05";
  sops.defaultSopsFile = ./secrets.sops.yaml;
  sops.age.sshKeyPaths = [ "/persist/etc/ssh/ssh_host_ed25519_key" ];
  modules.services.onepassword-systemd-credentials.enable = true;
  site.gatus.heartbeatToken = {
    gatusEnvironmentVariable = "GATUS_QUINE_EXTERNAL_TOKEN";
    onepasswordReference = "op://home-ops-prod/gatus/quine_external_endpoint_token";
  };
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  environment.persistence."/persist".directories = [ "/var/lib/containers" ];
  networking.hostId = lib.my.generateHostId config.networking.hostName;
  services.tailscale.extraSetFlags = [ "--ssh=true" ];

  time.timeZone = "Europe/Berlin";

  systemd.services.sops-install-secrets.before =
    lib.mkIf
      (
        config.modules.desktop.services.ha-mqtt.enable
        || config.modules.desktop.programs.voxtype.autostart.enable
      )
      [
        "user@${toString config.users.users.${username}.uid}.service"
      ];
  sops.secrets.netrc = {
    owner = username;
    mode = "0400";
  };
  sops.secrets."github_token" = {
    owner = username;
    mode = "0400";
  };
  sops.templates."nix.conf".owner = username;
  sops.templates."nix.conf".content = ''
    access-tokens = github.com=${config.sops.placeholder."github_token"}
  '';

  nix = {
    settings = {
      max-jobs = 4;
      cores = 6;
    };

    extraOptions = ''
      !include ${config.sops.templates."nix.conf".path}
    '';
  };

  environment.etc."determinate/config.json".text = builtins.toJSON {
    authentication = {
      additionalNetrcSources = [ config.sops.secrets.netrc.path ];
    };
  };

  home.nix-lan-cache.enable = true;

  nix.settings = {
    extra-substituters = [
      "https://cache.flox.dev"
      "https://cache.flakehub.com"
      "https://cache.nixos-cuda.org"
    ];
    extra-trusted-public-keys = [
      "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M="
      "flox-cache-public-1:7F4OyH7ZCnFhcze3fJdfyXYLQw/aV7GEed86nQ7IsOs="
      "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM="
      "cache.flakehub.com-4:Asi8qIv291s0aYLyH6IOnr5Kf6+OF14WVjkE6t3xMio="
      "cache.flakehub.com-5:zB96CRlL7tiPtzA9/WKyPkp3A2vqxqgdgyTVNGShPDU="
      "cache.flakehub.com-6:W4EGFwAGgBj3he7c5fNh9NkOXw0PUVaxygCVKeuvaqU="
      "cache.flakehub.com-7:mvxJ2DZVHn/kRxlIaxYNMuDG1OvMckZu32um1TadOR8="
      "cache.flakehub.com-8:moO+OVS0mnTjBTcOUh2kYLQEd59ExzyoW1QgQ8XAARQ="
      "cache.flakehub.com-9:wChaSeTI6TeCuV/Sg2513ZIM9i0qJaYsF+lZCXg0J6o="
      "cache.flakehub.com-10:2GqeNlIp6AKp4EF2MVbE1kBOp9iBSyo0UPR9KoR0o1Y="
    ];
  };

  networking.firewall.allowedTCPPorts = [
    8080
    8081
    8090
    1080
  ];
  networking.firewall.allowedUDPPorts = [ 67 ];
  networking.firewall.allowedTCPPortRanges = [
    {
      from = 3000;
      to = 3050;
    }
  ];
  networking.firewall.allowedUDPPortRanges = [
    {
      from = 3000;
      to = 3050;
    }
  ];

  networking.firewall.extraInputRules = ''
    iifname "svc" ip saddr { ${deweyServiceAddress} } tcp dport { ${toString config.services.ollama.port} } accept comment "Ollama for Paperless"
    iifname "svc" ip saddr { ${debordServiceAddress} } tcp dport { ${toString config.services.prometheus.exporters.nvidia-gpu.port} } accept comment "GPU metrics for Prometheus"
    iifname "svc" ip saddr { ${debordServiceAddress} } tcp dport { ${toString config.services.prometheus.exporters.node.port} } accept comment "Node metrics for Prometheus"
  '';

  services.prometheus.exporters.nvidia-gpu = {
    enable = true;
    listenAddress = serviceAddress;
  };
  systemd.services.prometheus-nvidia-gpu-exporter = {
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
  };

  modules.telemetry.prometheus-node-exporter = {
    enable = true;
    openFirewall = false;
  };
  services.prometheus.exporters.node.listenAddress = serviceAddress;
  systemd.services.prometheus-node-exporter = {
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
  };

  services.ollama = {
    host = serviceAddress;
    loadModels = [ "llama3.1" ];
  };
  systemd.services.ollama = {
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
  };

  modules = {
    motd = {
      enable = true;
      disks = [
        "/"
        "/nix"
        "/persist"
        "/home"
        "/boot"
        "/srv/data"
      ];
      units = [
        config.systemd.services.ollama.name
        config.systemd.services.syncthing.name
      ];
    };
    nix.pruneAgedGcroots.enable = true;
    nix.buildLimits = {
      enable = true;
      idleCpu = true;
      memoryHigh = "24G";
    };
    desktop = {
      wayland.enable = true;
      niri.enable = true;
      hyprpaper.enable = true;
      mako.enable = true;
      dconf.enable = true;
      greetd.enable = true;
      xdg.enable = true;
      random-apps.enable = true;
      fonts = {
        enable = true;
      };
      browsers = {
        firefox.enable = true;
        chromium.enable = true;
      };
      gaming.enable = false;
      services = {
        ha-mqtt = {
          enable = true;
          mqtt.host = "home.int.${domain.home}";
          mqtt.port = 1883;
          mqtt.tls.enable = false;
          mqtt.username = "quine";
          mqtt.passwordFile = "${credentialDir}/homeassistant-mqtt-password";
          credentialUnits = [ credentialUnit ];
          shutdown.enable = false;
        };
        hacompanion = {
          enable = true;
          environmentFile = "${credentialDir}/hacompanion.env";
          unitAfter = [ credentialUnit ];
          listenPort = 6669;
          settings = {
            homeassistant = {
              device_name = "quine";
              host = "https://home.${domain.home}";
            };
            notifications = {
              push_url = "http://10.9.4.3:6669/notifications";
              listen = ":6669";
            };
          };
        };
        swhkd = {
          enable = false;
          keybindings = lib.mapAttrs (_: v: lib.mkDefault v) {
            "super + e" = "wezterm";
          };
        };
      };
      programs = {
        #aseprite.enable = true;
        #calibre.enable = true;
        cad.enable = true;
        discord.enable = true;
        #element.enable = true;
        #element.work.enable = true;
        #element.workProxy = "${lanVpnGateway}:1081";
        fritzing.enable = false;
        junction.enable = true;
        kdeconnect.enable = true;
        kicad.enable = true;
        kitty.enable = true;
        wezterm.enable = true;
        ghostty.enable = true;
        #morgen.enable = true;
        musescore.enable = true;
        nextcloud.enable = true;
        nheko.enable = true;
        obs.enable = true;
        obs.cudaSupport = true;
        onepassword.autostart.enable = true;
        onepassword.enable = true;
        opencloud.enable = true;
        signal.enable = true;
        slack.enable = false;
        thunderbird-cli.enable = true;
        thunderbird.enable = true;
        thunderbird.autostart.enable = true;
        thunderbird.work.enable = true;
        thunderbird.work.proxy = "${lanVpnGateway}:1081";
        voxtype = {
          enable = true;
          autostart.enable = true;
          cudaSupport = true;
          environmentFile = "${credentialDir}/voxtype.env";
          credentialUnits = [ credentialUnit ];
        };
        #handy.enable = true;
        #handy.autostart.enable = true;
        #waydroid.enable = true;
        yubico.enable = true;
        #yubico.sshFidoAgent.enable = true;
      };
    };
    shell = {
      aria2.enable = true;
      attic.enable = true;
      atuin.enable = true;
      atuin.syncing.enable = true;
      direnv.enable = true;
      ffsend.enable = true;
      git.enable = true;
      #gpg-agent.enable = true;
      htop.enable = true;
      isd.enable = true;
      mpv.enable = true;
      ssh.enable = true;
      tmux.enable = true;
      #zellij.enable = true;
      #zellij.web.enable = true;
      zoxide.enable = true;
      zsh.enable = true;
      zsh.starship.enable = false;
      zsh.powerlevel10k.enable = true;
      random.enable = true;
    };
    services = {
      docker.enable = true;
      docker.enableOnBoot = false;
      podman.enable = true;
      text-embeddings-inference = {
        enable = true;
        instances = {
          reranker = {
            modelId = "Alibaba-NLP/gte-multilingual-reranker-base";
            modelRevision = "8215cf04918ba6f7b6a62bb44238ce2953d8831c";
            listenAddress = serviceAddress;
            listenInterface = "svc";
            allowedIPv4Ranges = [ "${debordServiceAddress}/32" ];
            maxConcurrentRequests = 512;
            maxBatchRequests = 128;
            maxBatchTokens = 32768;
            maxClientBatchSize = 512;
          };
          embeddings = {
            modelId = "sentence-transformers/all-MiniLM-L6-v2";
            modelRevision = "1110a243fdf4706b3f48f1d95db1a4f5529b4d41";
            dataDir = "/var/lib/text-embeddings-inference-embeddings";
            listenAddress = serviceAddress;
            listenInterface = "svc";
            allowedIPv4Ranges = [ "${deweyServiceAddress}/32" ];
            port = 4083;
            prometheusPort = 9083;
          };
        };
      };
      hindsight-decision = {
        enable = true;
        listenAddress = serviceAddress;
        listenInterface = "svc";
        allowedIPv4Ranges = [ "${debordServiceAddress}/32" ];
        gpuMemoryUtilization = 0.13;
        torchMemoryFraction = 0.18;
        extraArgs = [
          "--quantization"
          "fp8_per_tensor"
          "--limit-mm-per-prompt"
          (builtins.toJSON {
            image = 0;
            video = 0;
          })
        ];
      };
      subwave-analyzer = {
        enable = true;
        listenAddress = serviceAddress;
        listenInterface = "svc";
        port = 4084;
        allowedIPv4Ranges = [ "${deweyServiceAddress}/32" ];
        cacheNfsShare = "fast/services/subwave-cache";
      };
      nomad.enable = false;
      microsocks.enable = false;
      printing.enable = true;
      printing.drivers = [ pkgs.cups-brother-mfcl2750dw ];
      sshd.enable = true;
      flatpak.enable = true;
      #pi-web = {
      #  enable = true;
      #  ports.http = 8504;
      #  openFirewall = true;
      #};
      rclone.mounts = {
        Box = {
          enable = true;
          user = "ramblurr";
          group = "ramblurr";
          remote_name = "Box";
          mount_point = "/mnt/Box";
        };
        gdrive = {
          enable = true;
          user = "ramblurr";
          group = "ramblurr";
          remote_name = "google-personal";
          mount_point = "/mnt/gdrive";
        };
        gdrive-shared = {
          enable = true;
          user = "ramblurr";
          group = "ramblurr";
          remote_name = "google-personal";
          mount_point = "/mnt/gdrive-shared";
          extraOpts = [ "--drive-shared-with-me" ];
        };
      };
    };
    dev = {
      aven = {
        enable = true;
        server = {
          enable = true;
          address = config.site.hosts.quine.tailscaleIPv4;
        };
      };
      clojure.enable = true;
      clojure.jdk = pkgs.temurin-bin-27;
      janet.enable = true;
      #fennel.enable = true;
      #jetbrains.enable = true;
      node.enable = true;
      python.enable = true;
      random.enable = true;
    };

    editors = {
      emacs.enable = true;
      emacs.package = pkgs.emacs-pgtk;
      vim = {
        enable = true;
        extraPlugins = with pkgs.vimPlugins; [
          vim-surround
          vim-airline
          tabular
          vim-nix
          gruvbox-community
        ];
      };
    };
    impermanence.enable = true;
    impermanence.persistHomes = false;
    nix.gc.keepGenerations = null;
    boot.zfs.enable = true;
    boot.zfs.scrubPools = [ "rpool" ];
    boot.zfs.usePlymouth = false;
    vpn.mullvad.enable = false;
    vpn.tailscale.enable = true;
    vpn.tailscale.resolveTailnet.enable = true;
    vpn.tailscale.resolveTailnet.extraDomains = [ config.repo.secrets.global.domain.tailnetPlato ];
    firewall.enable = true;
    security.default.enable = true;
    hardware.keyboardio.enable = true;
    hardware.photon.enable = true;
    hardware.om-footswitch.enable = true;
    hardware.ryzen.enable = true;
    hardware.easyNvidia = {
      enable = true;
      withIntegratedGPU = false;
      advanced = {
        monitorControlSupport = true;
        usePageAttributeTable = true;
      };
      desktopEnvironment = "wlroots";
      vaapi = {
        enable = true;
        firefox = {
          enable = true;
          av1Support = true;
        };
      };
    };
    hardware.pipewire.enable = true;
    #hardware.pipewire.denoise.enable = true;
    users.enable = true;
    users.primaryUser.extraGroups = [
      "wheel"
      "dialout"
      "kvm"
      "docker"
      "audio"
      "flatpak"
      "input"
      "plugdev"
      "libvirtd"
      "media"
      "cdrom"
    ];
    #services.pcscd.readerConfig = '''';
    services.borgmatic = {
      enable = true;
      name = "aquinas.${domain.home}-mali";
      repositories = [
        {
          label = "mali";
          path = "\${NAS_REPOSITORY}";
        }
        {
          label = "offsite2";
          path = "\${OFFSITE_REPOSITORY2}";
        }
      ];
      exclude-patterns = [
        "etc/ssl"
        "persist/home/*/.m2"
        "persist/home/*/.cache"
        "persist/home/*/.var"
        "persist/home/*/.local/lib"
        "persist/home/*/.local/share/containers"
        "persist/home/*/.local/share/JetBrains"
        "persist/home/*/.local/share/volta"
        "persist/home/*/.local/share/lein"
        "persist/home/*/.local/share/Trash"
        "persist/home/*/.local/share/virtualenv"
        "persist/home/*/.local/share/yarn"
        "persist/home/*/.local/share/nvm"
        "persist/home/*/.local/state"
        "persist/home/*/.npm"
        "persist/home/*/.yarn"
        "persist/home/*/.vagrant.d/boxes"
        "*.pyc"
        "*/.vim*.tmp"
        "*/.DS_Store"
        "*/node_modules"
        "*/build"
        "*/target"
        "*/dist"
        "*/tmp"
        "*/bower_components"
        "*.idea"
        "*/.*~"
        "*/out"
        "*/.vagrant"
        "*/securedir"
        "*/encrypted"
        "*/ram"
        "*/cache"
        "*/.cache"
        "*/_cacache"
        "*/_lock"
        "*/*.tmp"
        "*/*.swp"
        "*/*~"
        "*/*-nas"
        "*/.Trash"
        "*/.terraform"
        "*/venv"
        "*/.gradle"
        "*/.*sync*.db"
        "*/.ansible"
      ];
    };
  };
  systemd.timers.borgmatic.timerConfig = {
    OnCalendar = lib.mkForce [
      ""
      "*-*-* 00:00:00"
    ];
    RandomizedDelaySec = lib.mkForce "30m";
  };
  environment.systemPackages = [
    pkgs.keybr-standalone
    pkgs.kdePackages.okular
    pkgs.kdePackages.dolphin
    pkgs.kdePackages.merkuro
    pkgs.kdePackages.krdc
  ];

  systemd.user.services.hacompanion.requires = [ credentialUnit ];

  myhm = _: {
    systemd.user.services.onepassword-credentials = {
      Unit.Description = "Fetch desktop service credentials from 1Password Connect";
      Service = {
        Type = "oneshot";
        RemainAfterExit = true;
        UMask = "0077";
        ExecStart = pkgs.writeShellScript "onepassword-credentials" ''
          set -eu
          read=${lib.getExe config.modules.dev.llms.onepasswordConnect.package}
          mistral=$($read op://LLM/Mistral-quine/credential)
          elevenlabs=$($read op://LLM/ElevenLabs-quine/credential)
          hass=$($read op://home-ops-prod/vmxwbsjwa6ziohzyg63xfbveai/credential)
          mqtt=$($read op://home-ops-prod/ln3ygj3s5aeexoma6trqfdgbkq/password)
          ${pkgs.coreutils}/bin/mkdir -p ${credentialDir}
          printf 'VOXTYPE_WHISPER_API_KEY=%s\nELEVENLABS_API_KEY=%s\n' "$mistral" "$elevenlabs" > ${credentialDir}/voxtype.env
          printf 'HASS_TOKEN=%s\nHASS_DEVICE_NAME=quine\n' "$hass" > ${credentialDir}/hacompanion.env
          printf '%s' "$mqtt" > ${credentialDir}/homeassistant-mqtt-password
          ${lib.concatStrings (
            lib.mapAttrsToList (host: forge: ''
              $read ${forge.reference} > ${gitTokenFile host}
            '') gitForgeTokens
          )}
        '';
        ExecStopPost = "${pkgs.coreutils}/bin/rm -rf ${credentialDir}";
      };
    };
    programs.git.settings.credential = lib.mapAttrs' (
      host: forge:
      lib.nameValuePair "https://${host}" {
        helper = [
          ""
          "${gitCredentialHelper host forge}"
        ];
      }
    ) gitForgeTokens;
    nix.registry.nixpkgs.flake = actual-nixpkgs;
    home.packages = with pkgs; [
      libation
    ];
  };
}

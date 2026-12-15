{
  config,
  pkgs,
  lib,
  ...
}:
let
  inherit (config.networking) hostName;
  nadApiPort = config.repo.secrets.home-ops.ports.nad-api;
in
{
  imports = [
    ./hardware.nix
    ./disk-config.nix
    ./networking.nix
    ./label-printer.nix
    ./microvm-host.nix
    ./moot-ha.nix
    ./household-swamp.nix
    ./moot-hindsight.nix
    ./prometheus.nix
    #./grafana
    ../../config
    ../../config/home-ops.nix
    ../../modules/site-net
  ];
  determinate.enable = false;
  # Nix builds must never take CPU or disk time from the Home Assistant VM.
  nix.daemonCPUSchedPolicy = "idle";
  nix.daemonIOSchedClass = "idle";
  assertions = [
    {
      assertion = builtins.elem {
        Address = "${
          builtins.head config.site.net.svc.hosts4.${hostName}
        }/${toString config.site.net.svc.subnet4Len}";
      } config.systemd.network.networks."30-svc".addresses;
      message = "Debord must have its static service-network address for Hindsight reranking.";
    }
  ];
  system.stateVersion = "24.05";
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  repo.secretFiles.home-ops = ../../secrets/home-ops.nix;
  sops.defaultSopsFile = ./secrets.sops.yaml;
  modules.motd = {
    enable = true;
    disks = [
      "/"
      "/nix"
      "/persist"
      "/boot"
      config.modules.services.musicbrainz.dataDir
    ];
    units = [
      config.systemd.services.nad-api.name
      config.systemd.services.linux-voice-assistant.name
    ];
  };
  modules.boot.zfs.trimPools = [
    "rpool"
    "tank"
  ];

  security.rtkit.enable = true;

  environment.systemPackages = [
    pkgs.alsa-utils
    pkgs.pipewire
    pkgs.wireplumber
    pkgs.pulsemixer
    pkgs.jless
    pkgs.linux-voice-assistant-unstable
    pkgs.gptfdisk
    pkgs.parted
  ];
  users.users.ramblurr = {
    extraGroups = [ "pipewire" ];
    linger = true;
  };
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    pulse.enable = false;
    jack.enable = false;
    wireplumber.enable = true;
    audio.enable = true;
    systemWide = true;
  };
  home-ops = {
    enable = true;
    containers.enable = true;
    hypervisor.enable = true;
    dns.resolveTailnet = true;
    apps = {
      hindsight.enable = true;
      musicbrainz.enable = true;
    };
  };
  # Preserve the existing routes; normal DNS ingress is through dewey.
  modules.services.ingress-home-assistant.enable = true;
  modules.services.ingress-octoprint.enable = true;
  modules.services.caddy.edge = {
    certificateHosts = map (host: "${host}.${config.repo.secrets.global.domain.home}") [
      "hindsight"
      "home"
      "musicbrainz"
      "nad"
      "octoprint"
      "status"
    ];
    acmeEmail = config.repo.secrets.global.email.acme;
    redirectStatus = 301;
  };
  modules.services.gatus = {
    enable = true;
    domain = "status.${config.repo.secrets.global.domain.home}";
    allowedRemoteIPs = [
      config.site.net.prim.subnet4
      (lib.head config.site.net.mgmt.hosts4.mootforge)
      "100.64.0.0/10"
    ];
  };
  services.gatus.settings.endpoints = [
    {
      name = "Gatus";
      group = config.site.gatus.groups.infrastructure;
      url = "http://127.0.0.1:${toString config.modules.services.gatus.port}/";
      interval = "1m";
      conditions = [ "[STATUS] == 200" ];
    }
  ];
  modules.services.musicbrainz.zfsDataset = "tank/encrypted/musicbrainz";
  modules.services.hindsight = {
    llm = {
      retain.profile = "cliproxy-gpt-6-luna";
      consolidation.profile = "hetzner-qwen4-35b-a3b";
      reflect.profile = "cliproxy-gpt-6-luna";
      pageRefresh.profile = "cliproxy-gpt-6-luna";
    };
    embeddings = {
      profile = "local-bge-small-en-v1.5";
      stagedProfile = "hetzner-bge-m3";
    };
    decisionModel = {
      provider = "hindsight";
      baseUrl = "http://${builtins.head config.site.net.svc.hosts4.quine}:4085";
      model = "hs-decide-1-flash";
      tokenizer = "hs-decide-1-flash";
      maxRequestTokens = 26000;
      apiKey = "hindsight-decision";
    };
    # Temporary CPU-only profile to limit contention between local Hindsight jobs.
    extraEnvironment = {
      HINDSIGHT_API_RECALL_DECISION_MODEL_PROVIDER = "hindsight";
      HINDSIGHT_API_RECALL_DECISION_MODEL_FALLBACK = "true";
      HINDSIGHT_API_LLM_TRACE_RETENTION_DAYS = "90";
      HINDSIGHT_API_LLM_TRACE_MAX_CHARS = "2000";

      # Active GPU reranker.
      HINDSIGHT_API_RERANKER_PROVIDER = "tei";
      HINDSIGHT_API_RERANKER_TEI_URL = "http://${builtins.head config.site.net.svc.hosts4.quine}:8082";
      HINDSIGHT_API_RERANKER_TEI_BATCH_SIZE = "128";
      HINDSIGHT_API_RERANKER_TEI_MAX_CONCURRENT = "4";
      HINDSIGHT_API_RERANKER_TEI_HTTP_TIMEOUT = "5";
      HINDSIGHT_API_RERANKER_MAX_CANDIDATES = "1000";

      # Used only when RERANKER_PROVIDER is changed back to local.
      HINDSIGHT_API_RERANKER_LOCAL_BUCKET_BATCHING = "true";
      HINDSIGHT_API_RERANKER_LOCAL_MAX_CONCURRENT = "1";

      # Workload controls.
      HINDSIGHT_API_CONSOLIDATION_MAX_COMPLETION_TOKENS = "16384";
      HINDSIGHT_API_CONSOLIDATION_LLM_MAX_CONCURRENT = "3";
      HINDSIGHT_API_CONSOLIDATION_LLM_PARALLELISM = "3";
      #HINDSIGHT_API_RETAIN_BATCH_ENABLED = "true";
      HINDSIGHT_API_RETAIN_LLM_MAX_CONCURRENT = "8";
      HINDSIGHT_API_WORKER_MAX_SLOTS = "4";
      HINDSIGHT_API_ENABLE_KB = "false";
    };
    banks = {
      main.config = import ./hindsight-main-bank.nix { inherit lib; };
    }
    // lib.listToAttrs (
      map (
        member:
        lib.nameValuePair member.bank {
          config = import ./hindsight-mycroft-bank.nix { inherit lib member; };
        }
      ) (import ../../config/moot-members.nix).homestead
    );
  };
  home.nix-lan-cache.enable = true;
  myhm = _: {
    #home.persistence."/persist${ramblurr.homeDirectory}" = {
    #  directories = [ { directory = "work"; } ];
    #};
  };

  # Merge in the site secrets
  site = config.repo.secrets.site.site // {
    gatus.endpoints = [
      {
        name = "NAD API";
        group = config.site.gatus.groups.home;
        url = "https://nad.${config.repo.secrets.global.domain.home}/api";
      }
    ];
  };
  systemd.network = {
    links = {
      "10-lan0" = {
        matchConfig.PermanentMACAddress = config.repo.secrets.site.site.hosts.debord.interfaces.lan0.hwaddr;
        linkConfig.Name = "lan0";
      };
      "10-lan1" = {
        matchConfig.PermanentMACAddress = config.repo.secrets.local.lan1.hwaddr;
        linkConfig.Name = "lan1";
      };
    };

    networks = {
      "10-lan1" =
        let

          hostConfig = config.site.hosts.${hostName};
          hostBridges = lib.naturalSort (
            lib.mori.keys (lib.mori.filter (_: iface: iface.type == "bridge") hostConfig.interfaces)
          );
          vlansForThisIface = lib.mori.filter (
            bridgeName:
            (hostConfig.interfaces.${bridgeName}.parent != null)
            && (hostConfig.interfaces.${bridgeName}.parent == "lan1")
          ) hostBridges;
        in
        {
          matchConfig.Name = "lan1";
          networkConfig = {
            DHCPServer = false;
            VLAN = map (net: "vlan-${net}") vlansForThisIface;
            LinkLocalAddressing = false;
            LLDP = true;
            EmitLLDP = true;
            Description = "I am the 10gbe sfp+ link";
          };
          linkConfig = {
            MTUBytes = 9000;
            RequiredForOnline = "carrier";
          };
        };
    };
  };
  modules.server.virtd-host.net.prim.iface = "prim";
  services.linux-voice-assistant = {
    enable = true;
    openFirewall = true;
    user = "ramblurr";
    group = "audio";
    name = "kitchen-announce-satellite";
    audioOutputDevice = "pipewire";
    outputOnly = true;
  };
  services.nad-api = {
    enable = true;
    openFirewall = true;
    user = "ramblurr";
    group = "ramblurr";
    devices = [
      {
        name = "nadt778";
        host = "nad-t778-living-room.prim.${config.repo.secrets.global.domain.home}";
        port = 23;
      }
    ];
    http.ip = "127.0.0.1";
    http.port = nadApiPort;
  };
  modules.services.caddy.routes.nad = {
    publicHost = "nad.${config.repo.secrets.global.domain.home}";
    upstream = "http://127.0.0.1:${toString nadApiPort}";
  };
}

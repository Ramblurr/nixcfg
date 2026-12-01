{
  config,
  pkgs,
  lib,
  ...
}:
let
  inherit (config.networking) hostName;
  nadApiPort = config.repo.secrets.home-ops.ports.nad-api;
  hindsightConversationMission = lib.replaceStrings [ "\n" ] [ " " ] (
    lib.trim ''
      Extract durable knowledge useful in future coding sessions across projects:
      the user's stated or repeatedly demonstrated preferences (coding style,
      languages, libraries, tooling, testing, review, documentation, communication,
      workflow); project conventions, architecture, commands and dependencies;
      technical decisions and their rationale; operational constraints; recurring
      failure modes and the fixes that worked. Name the project each fact belongs
      to. Do not turn a choice made in one project into a user-wide preference
      unless the user says so or it recurs across projects. Distinguish adopted,
      verified decisions from proposals, hypotheses and assistant claims. Ignore
      raw tool output, file contents and source code, logs, model thinking,
      temporary task state, one-off failures with no reusable lesson, and anything
      that came from the memory system itself (recalled or injected memories,
      memory tool results).
    ''
  );
in
{
  imports = [
    ./hardware.nix
    ./disk-config.nix
    ./networking.nix
    ./label-printer.nix
    ./microvm-host.nix
    ./moot-ha.nix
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
      retain.profile = "openai-codex-gpt-5.4-mini";
      consolidation.profile = "openai-codex-gpt-5.4-mini";
      #consolidation.profile = "cerebras-gpt-oss-120b";
      reflect.profile = "openai-codex-gpt-5.4-mini";
    };
    embeddings.profile = "local-bge-small-en-v1.5";
    # Temporary CPU-only profile to limit contention between local Hindsight jobs.
    extraEnvironment = {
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
      HINDSIGHT_API_CONSOLIDATION_LLM_MAX_CONCURRENT = "3";
      HINDSIGHT_API_CONSOLIDATION_LLM_PARALLELISM = "3";
      #HINDSIGHT_API_RETAIN_BATCH_ENABLED = "true";
      HINDSIGHT_API_RETAIN_LLM_MAX_CONCURRENT = "8";
      HINDSIGHT_API_WORKER_MAX_SLOTS = "4";
    };
    banks.main.config = {
      retain_extraction_mode = "concise";
      retain_mission = hindsightConversationMission;
      retain_default_strategy = "conversation";
      retain_strategies.conversation = {
        retain_mission = hindsightConversationMission;
        retain_extraction_mode = "concise";
        retain_chunk_size = 12000;
      };
      enable_observations = false;
      enable_auto_consolidation = false;
      knowledge_page_default_trigger = {
        refresh_after_consolidation = false;
        refresh_cron = null;
      };
    };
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

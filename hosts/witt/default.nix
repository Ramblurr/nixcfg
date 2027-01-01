{
  config,
  inputs,
  pkgs,
  ...
}:
let
  inherit (config.modules.users.primaryUser) username;
  machine-id = "798016ab36504bd0a5397317013bedba";
  defaultSopsFile = ./secrets.sops.yaml;
in
{
  imports = [
    ./disk-config.nix
    ./hardware.nix
    ./home.nix
    ./syncthing.nix
    ../../config
    ../../config/workstation-impermanence.nix
  ];
  system.stateVersion = "24.05";
  sops.defaultSopsFile = defaultSopsFile;
  sops.age.sshKeyPaths = [ "/persist/etc/ssh/ssh_host_ed25519_key" ];
  environment.etc."machine-id".text = machine-id;

  time.timeZone = "Europe/Berlin";
  networking = {
    networkmanager.enable = true;
    hostId = pkgs.lib.concatStringsSep "" (
      pkgs.lib.take 8 (
        pkgs.lib.stringToCharacters (builtins.hashString "sha256" config.networking.hostName)
      )
    );
    # oh boy, https://discourse.nixos.org/t/connected-to-mullvadvpn-but-no-internet-connection/35803/11
    resolvconf.enable = false;
  };
  services.resolved.enable = true;
  services.timesyncd.enable = true;
  hardware.bluetooth = {
    enable = true;
    powerOnBoot = true;
    settings.General.Experimental = true;
  };

  home.nix-lan-cache.enable = true;
  environment.systemPackages = [
    pkgs.konveyor
    pkgs.keybr-standalone
    inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.aven
  ];

  modules = {
    nix.pruneAgedGcroots.enable = true;
    impermanence.enable = true;
    boot.zfs.enable = true;
    boot.zfs.usePlymouth = false;
    boot.zfs.scrubPools = [ "rpool" ];
    vpn.mullvad = {
      enable = true;
      autoLogin.enable = false;
    };
    vpn.tailscale.enable = true;
    telemetry.prometheus-node-exporter = {
      enable = true;
      openFirewall = false;
    };
    firewall.enable = true;
    security.default.enable = true;
    hardware.pipewire.enable = true;
    #hardware.pipewire.denoise.enable = true;
    users.enable = true;
    users.primaryUser.extraGroups = [
      "wheel"
      "kvm"
      "docker"
      "audio"
      "flatpak"
      "input"
      "plugdev"
      "libvirtd"
    ];

    desktop = {
      kde.enable = true;
      kde.sddm.hideUsers = [ username ];
      xdg.enable = true;
      browsers = {
        firefox.enable = true;
        chromium.enable = true;
      };

      fonts = {
        enable = true;
      };
      programs = {
        #cad.enable = true;
        #junction.enable = true;
        kdeconnect.enable = true;
        ghostty.enable = true;
        #element.enable = true;
        nextcloud.enable = true;
        #nheko.enable = true;
        onepassword.enable = true;
        signal.enable = true;
        thunderbird.enable = true;
        thunderbird.work.enable = false;
        musescore.enable = true;
        yubico.enable = true;
        yubico.sshFidoAgent.enable = true;
      };
    };
    shell = {
      aria2.enable = true;
      atuin.enable = true;
      atuin.syncing.enable = true;
      direnv.enable = true;
      git.enable = true;
      gpg-agent.enable = false;
      htop.enable = true;
      isd.enable = true;
      random.enable = true;
      ssh.enable = true;
      tmux.enable = true;
      zoxide.enable = true;
      zsh.enable = true;
      zsh.powerlevel10k.enable = false;
      zsh.starship.enable = true;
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

    services = {
      docker.enable = true;
      docker.enableOnBoot = false;
      flatpak.enable = true;
      #microsocks.enable = true;
      podman.enable = true;
      printing.enable = true;
      printing.drivers = [
        pkgs.hplip
        pkgs.hplipWithPlugin
        pkgs.cups-brother-mfcl2750dw
      ];
      sshd.enable = true;
    };
    dev = {
      clojure.enable = true;
      #janet.enable = true;
      #jetbrains.enable = true;
      node.enable = true;
      python.enable = true;
      random.enable = true;
      llms = {
        profile.enable = true;
        desktop.enable = true;
        onepasswordConnect = {
          enable = true;
          host = config.modules.services.onepassword-connect.tailnetUrl;
        };
        proxy.enable = true;
        t3 = {
          desktop.enable = true;
          tailscaleServePort = 8443;
          startAtBoot = true;
        };
      };
    };
    hardware.keyboardio.enable = true;
  };

  environment.persistence."/persist".directories = [ "/var/lib/bluetooth" ];

  services.tailscale.extraSetFlags = [
    "--accept-routes=false"
    "--ssh=true"
  ];
}

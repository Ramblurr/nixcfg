{
  config,
  pkgs,
  lib,
  inputs,
  ...
}:
let
  mjpegStreamerPort = 8080;
  ffmpeg = pkgs.rpi.ffmpeg_8-headless;
  # Octostream only runs headless MJPEG capture. Dropping the preview and
  # post-processing backends avoids building OpenCV, full ffmpeg and SDL on ARM.
  # nixos-raspberrypi's 1.13.0 hash predates a moved upstream tag, and the
  # current 1.13.0 needs a newer libcamera, so pin 1.12.0.
  rpicamApps =
    (pkgs.rpi.rpicam-apps.override {
      inherit ffmpeg;
      withDrmPreview = false;
      withEglPreview = false;
      withWaylandPreview = false;
      withQtPreview = false;
      withOpenCVPostProc = false;
    }).overrideAttrs
      {
        version = "1.12.0";
        src = pkgs.fetchFromGitHub {
          owner = "raspberrypi";
          repo = "rpicam-apps";
          rev = "v1.12.0";
          hash = "sha256-u/VdAHCiXlc9MDHcVG2DPKqnQGEynlXIieHuAkcTarQ=";
        };
        mesonFlags = [
          "-Denable_libav=enabled"
          "-Denable_drm=disabled"
          "-Denable_egl=disabled"
          "-Denable_qt=disabled"
          "-Denable_opencv=disabled"
          "-Denable_tflite=disabled"
          "-Denable_hailo=disabled"
        ];
      };
in
{
  imports = [
    inputs.nixos-raspberrypi.nixosModules.nixpkgs-rpi
    ./hardware.nix
    ./plugins.nix
    ../../config
  ];
  system.stateVersion = "25.11";
  environment.etc."machine-id".text = config.repo.secrets.local.machineId;
  sops.defaultSopsFile = ./secrets.sops.yaml;
  time.timeZone = "Europe/Berlin";

  modules = {
    shell = {
      htop.enable = true;
      tmux.enable = true;
      zsh.enable = true;
    };
    services = {
      sshd.enable = true;
    };
    editors.vim.enable = true;
    telemetry.prometheus-node-exporter.enable = true;
    impermanence.enable = false;
    boot.zfs.enable = false;
    users.enable = true;
    users.userborn.enable = false;
    users.headless.enable = true;
    users.primaryUser.extraGroups = [ "wheel" ];
    hardware.fwupd.enable = false;
    hardware.udisks2.enable = false;
    hardware.rpi.camera-rpi-v2.enable = true;
  };
  home.wifi.iot.enable = true;
  services.tailscale.enable = true;
  networking = {
    useDHCP = true;
    interfaces.eth0.useDHCP = true;
  };
  networking.firewall.allowedTCPPorts = [ mjpegStreamerPort ];
  users.users.octoprint.extraGroups = [
    "video"
  ];

  environment.systemPackages = [
    ffmpeg
    pkgs.v4l-utils # camera control
  ];

  services.octoprint = {
    enable = true;
    user = "octoprint";
    stateDir = "/var/lib/octoprint";
    port = 5000;
    openFirewall = true;
    plugins =
      plugins: with plugins; [
        camerasettings
        mqtt
        octoprint-homeassistant
        octoprint-cancelobject
        octoprint-costestimation
        octoprint-dashboard
        displaylayerprogress
        octoprint-excluderegion
        octoprint-filemanager
        octoprint-powerfailure
        octoprint-prettygcode
        octoprint-preheat
        octoprint-printtimegenius
        octoprint-prusaslicerthumbnails
        octoprint-printjobhistory
        octoprint-slicerestimator
        octoprint-spoolmanager
        #octoprint-tplinksmartplug
        octoprint-uicustomizer
      ];
    extraConfig = {
      webcam.ffmpeg = lib.getExe ffmpeg;
      server = {
        commands = {
          serverRestartCommand = "/run/wrappers/bin/sudo /run/current-system/sw/bin/systemctl restart octoprint";
          systemRestartCommand = "/run/wrappers/bin/sudo /run/current-system/sw/bin/systemctl reboot";
          systemShutdownCommand = "/run/wrappers/bin/sudo /run/current-system/sw/bin/systemctl poweroff";
        };
      };
      plugins = rec {
        _disabled = [

          "firmware_check"
          "softwareupdate"
        ];
      };
    };
  };
  systemd.services.octostream = {
    description = "MJPEG stream for OctoPrint";
    wantedBy = [ "multi-user.target" ];
    after = [ "network.target" ];
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.python3} ${./mjpeg_server.py} ${toString mjpegStreamerPort} ${rpicamApps}/bin/rpicam-vid -t 0 --codec mjpeg --inline --mode 1640:1232:10:P --width 1280 --height 960 --framerate 10 --vflip --hflip -n -o -";
      Restart = "always";
      RestartSec = "5s";
      SupplementaryGroups = [ "video" ];
      DynamicUser = true;
    };
  };

  security = {
    sudo.enable = true;
    sudo.wheelNeedsPassword = false;
    sudo.extraRules =
      let
        nopasswd = command: {
          inherit command;
          options = [
            "NOPASSWD"
            "SETENV"
          ];
        };
      in
      [
        {
          users = [ "octoprint" ];
          runAs = "root";
          commands = [ (nopasswd "/run/current-system/sw/bin/systemctl reboot") ];
        }
        {
          users = [ "octoprint" ];
          runAs = "root";
          commands = [ (nopasswd "/run/current-system/sw/bin/systemctl poweroff") ];
        }
        {
          users = [ "octoprint" ];
          runAs = "root";
          commands = [ (nopasswd "/run/current-system/sw/bin/systemctl restart octoprint") ];
        }
      ];
  };

  users.groups.dialout.members = [ "octoprint" ];
  users.groups.video.members = [ "octoprint" ];
  #boot.zfs.enabled = lib.mkDefault false;
  services.udev.enable = true;
  services.udev.extraRules = ''
    # fixes "Could not open any dmaHeap device"
    # https://raspberrypi.stackexchange.com/a/141107
    SUBSYSTEM=="dma_heap", GROUP="video", MODE="0660"
  '';
  system.activationScripts.octostreamDmaHeapTrigger = ''
    if [ -d /sys/class/dma_heap ]; then
      ${pkgs.systemd}/bin/udevadm control --reload-rules || true
      ${pkgs.systemd}/bin/udevadm trigger --subsystem-match=dma_heap || true
    fi
  '';
}

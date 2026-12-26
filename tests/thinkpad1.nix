# Read-only policy regression check against the real private host configurations.
nixosConfigurations:
let
  c = nixosConfigurations.thinkpad1.config;
  lib = nixosConfigurations.thinkpad1.pkgs.lib;
  family = c.modules.users.primaryUser.username;
  user = c.users.users.${family};
  admin = c.users.users.ramblurr;
  hm = c.home-manager.users.${family};
  existing =
    name:
    let
      old = nixosConfigurations.${name}.config;
      oldHm = old.home-manager.users.ramblurr;
    in
    old.modules.users.primaryUser.username == "ramblurr"
    && old.systemd.user.services.flatpak-auto-update.enable
    && old.systemd.user.timers.flatpak-auto-update.enable
    && old.systemd.user.timers.flatpak-auto-update.timerConfig.OnCalendar == "daily"
    && old.services.openssh.openFirewall
    && oldHm.systemd.user.services.t3code.Install.WantedBy == [ "default.target" ]
    && !(oldHm.home.activation ? t3codeDesktopSettings)
    && !(oldHm.systemd.user.sessionVariables ? CODEX_HOME);
  checks = {
    vmIsolation =
      let
        v = c.virtualisation.vmVariant;
      in
      v.networking.hostName == "thinkpad1-vm"
      && v.sops.secrets == { }
      && !v.services.tailscale.enable
      && !v.services.openssh.enable
      && !v.services.syncthing.enable
      && v.users.users.viki.password == "test"
      && v.users.users.viki.hashedPasswordFile == null
      && v.users.users.ramblurr.hashedPasswordFile == null
      && !(v.fileSystems ? "/boot")
      && c.users.users.viki.password == null
      && c.users.users.viki.hashedPasswordFile != null;
    stable = c.system.nixos.release == "26.11";
    fingerprintDisabled =
      !c.services.fprintd.enable
      && lib.all (pam: !lib.hasInfix "pam_fprintd.so" pam.text) (
        builtins.attrValues c.security.pam.services
      )
      && lib.hasInfix "substack login" c.security.pam.services.plasmalogin.text;
    onePasswordAutostart =
      hm.xdg.configFile."autostart/1password.desktop".enable
      &&
        toString hm.xdg.configFile."autostart/1password.desktop".source
        == "${c.programs._1password-gui.package}/share/applications/1password.desktop";
    pinLogin =
      c.security.pinpam.enable
      &&
        c.security.pinpam.auth.services == [
          "login"
          "kde"
          "polkit-1"
        ]
      && lib.all (
        service:
        let
          auth = c.security.pam.services.${service}.rules.auth;
        in
        auth.pinpam.control == "sufficient"
        && auth.pinpam.args == [ "use_first_pass" ]
        && auth.pinpam-viki-only.order > auth.unix.order
        && auth.pinpam-viki-only.order + 1 == auth.pinpam.order
        && auth.pinpam.order < auth.deny.order
        &&
          auth.pinpam-viki-only.args == [
            "user"
            "!="
            "viki"
            "quiet"
          ]
      ) c.security.pinpam.auth.services
      && !(c.security.pam.services.sudo.rules.auth ? pinpam)
      && !(c.security.pam.services.sshd.rules.auth ? pinpam)
      && c.systemd.services."polkit-agent-helper@".serviceConfig.PrivateDevices == "no"
      &&
        builtins.elem "/dev/tpmrm0 rw"
          c.systemd.services."polkit-agent-helper@".serviceConfig.DeviceAllow
      && builtins.elem "/dev/ptmx rw" c.systemd.services."polkit-agent-helper@".serviceConfig.DeviceAllow
      && !builtins.elem "tss" c.users.users.viki.extraGroups;
    walletPostLogin =
      let
        auth = c.security.pam.services.plasmalogin.rules.auth;
      in
      c.security.pinpam.masterKey.enable
      && c.security.pinpam.masterKey.services == { }
      && auth.login.control == "substack"
      && auth.wallet-viki-only.order == auth.login.order + 1
      && auth.wallet-viki-only.control == "[success=1 default=ignore]"
      &&
        auth.wallet-viki-only.args == [
          "user"
          "!="
          "viki"
          "quiet"
        ]
      && auth.wallet-master-key.order == auth.login.order + 2
      && auth.wallet-master-key.control == "optional"
      && auth.wallet-capture.order == auth.login.order + 3
      && auth.wallet-capture.modulePath == c.security.pam.services.login.rules.auth.kwallet.modulePath
      &&
        lib.all (service: !lib.hasInfix "libpinpam_master_key.so" c.security.pam.services.${service}.text)
          [
            "login"
            "kde"
            "polkit-1"
            "sshd"
            "sudo"
          ];
    atopLogConversion =
      c.systemd.services.atop.environment.LOGGENERATIONS == "60"
      && builtins.elem "TimeoutStartSec=1h" (lib.splitString "\n" c.systemd.units."atop.service".text);
    slowUnlock = builtins.elem "x-systemd.device-timeout=0" c.fileSystems."/".options;
    bootPrompt = c.boot.plymouth.theme == "catppuccin-mocha";
    ordinarySsh = builtins.elem "--ssh=false" c.services.tailscale.extraSetFlags;
    diskLayout =
      c.fileSystems."/".fsType == "btrfs"
      && c.fileSystems."/home".fsType == "btrfs"
      && c.disko.devices.disk.main.device == c.repo.secrets.local.systemDisk
      && c.disko.devices.disk.main.content.partitions.encrypted.content.type == "luks"
      && c.disko.devices.disk.main.content.partitions.encrypted.content.content.vg == "thinkpad1"
      && c.disko.devices.lvm_vg.thinkpad1.lvs.swap.size == "24G";
    hibernation =
      c.boot.initrd.systemd.tpm2.enable
      && c.boot.resumeDevice == "/dev/thinkpad1/swap"
      && map (s: s.device) c.swapDevices == [ "/dev/thinkpad1/swap" ]
      && !c.disko.devices.lvm_vg.thinkpad1.lvs.swap.content.randomEncryption
      && !builtins.elem "nohibernate" c.boot.kernelParams;
    homeSnapshots =
      c.services.snapper.configs.home.SUBVOLUME == "/home"
      && c.services.snapper.configs.home.TIMELINE_CREATE
      && c.services.snapper.configs.home.TIMELINE_CLEANUP
      && c.services.snapper.configs.home.TIMELINE_LIMIT_HOURLY == 24
      && builtins.elem "sh:home/.snapshots" c.modules.services.borgmatic.exclude-patterns
      && c.virtualisation.vmVariant.services.snapper.configs == { };
    syncthing =
      c.services.syncthing.enable
      && c.services.syncthing.user == family
      && c.services.syncthing.guiAddress == "127.0.0.1:8384"
      && c.services.syncthing.overrideDevices
      && c.services.syncthing.overrideFolders
      && c.services.syncthing.key == c.sops.secrets.syncthing-key.path
      && c.services.syncthing.cert == c.sops.secrets.syncthing-cert.path
      && c.sops.secrets.syncthing-key.owner == family
      && c.sops.secrets.syncthing-cert.owner == family
      && builtins.length (builtins.attrNames c.services.syncthing.settings.devices) == 8
      && builtins.length (builtins.attrNames c.services.syncthing.settings.folders) == 3
      && c.services.syncthing.settings.folders."default".path == "${user.home}/Sync/Default Folder"
      && c.services.syncthing.settings.folders.CaseyPC.path == "${user.home}/Sync/CaseyPC"
      && c.services.syncthing.settings.folders."My Devices".path == "${user.home}/Sync/My Devices"
      && builtins.length c.services.syncthing.settings.folders.CaseyPC.devices == 7
      && c.services.syncthing.settings.folders.CaseyPC.paused
      && c.services.syncthing.settings.folders.CaseyPC.versioning.type == "staggered"
      && c.systemd.services.syncthing.environment.STNODEFAULTFOLDER == "true";
    backupPlan =
      c.modules.services.borgmatic.name == "thinkpad1"
      &&
        c.services.borgmatic.settings.source_directories == [
          "/home"
          "/etc"
        ]
      && builtins.length c.modules.services.borgmatic.repositories == 2
      && !c.virtualisation.vmVariant.services.borgmatic.enable;
    locale =
      c.time.timeZone == "Europe/Vienna"
      && c.i18n.defaultLocale == "en_US.UTF-8"
      && c.console.keyMap == "de"
      && c.services.xserver.xkb.layout == "at";
    accounts =
      user.uid == 1000
      &&
        user.extraGroups == [
          "networkmanager"
          "lpadmin"
        ]
      && admin.uid == 1001
      && admin.extraGroups == [ "wheel" ];
    passwords = user.hashedPasswordFile != null && admin.hashedPasswordFile != null;
    secretWiring =
      c.modules.users.primaryUser.name == c.repo.secrets.local.primaryUserName
      && builtins.pathExists (c.node.secretsDir + "/local.nix")
      && lib.hasSuffix "/hosts/thinkpad1/secrets.sops.yaml" (toString c.sops.defaultSopsFile);
    desktop =
      c.services.desktopManager.plasma6.enable
      && !c.services.displayManager.sddm.enable
      && c.services.displayManager.plasma-login-manager.enable
      && c.services.displayManager.plasma-login-manager.settings.Greeter.PreselectedUser == family
      && !c.modules.desktop.kde.krohnkite.enable;
    flatpak =
      c.services.flatpak.enable
      && lib.any (
        cmd: lib.hasInfix "remote-add --user --if-not-exists flathub" cmd
      ) hm.systemd.user.services.flathub-user.Service.ExecStart;
    noAutomaticUpdates =
      !c.system.autoUpgrade.enable
      && !(c.systemd.user.services ? flatpak-auto-update)
      && !(c.systemd.user.timers ? flatpak-auto-update);
    remoteAdmin =
      c.services.tailscale.enable
      && c.services.openssh.enable
      && !c.services.openssh.openFirewall
      && !c.services.openssh.settings.PasswordAuthentication
      && !c.services.openssh.settings.KbdInteractiveAuthentication
      && !(builtins.elem 22 c.networking.firewall.allowedTCPPorts)
      && builtins.elem "tailscale0" c.networking.firewall.trustedInterfaces
      && admin.openssh.authorizedKeys.keys != [ ];
    noWorkstationServices =
      !c.virtualisation.docker.enable
      && !c.virtualisation.podman.enable
      && !c.virtualisation.libvirtd.enable
      && !c.modules.impermanence.enable;
    agents =
      let
        llms = c.modules.dev.llms;
        providers = llms.t3.settings.providerInstances;
        packageNames = map lib.getName hm.home.packages;
      in
      llms.proxy.enable
      && lib.hasPrefix "https://moot-llm." llms.proxy.url
      && llms.codex.settings.model_provider == "openai"
      && llms.codex.settings.model_providers.cliproxy.env_key == "CLIPROXY_API_KEY"
      && builtins.elem "codex-moot" packageNames
      && providers.codex.config.binaryPath == "${hm.home.profileDirectory}/bin/codex-moot"
      && llms.codex.settings.model_providers.cliproxy.base_url == "${llms.proxy.url}/v1"
      && llms.claude.settings.env.ANTHROPIC_BASE_URL == llms.proxy.url
      && builtins.elem llms.codex.finalPackage hm.home.packages
      && builtins.elem llms.claude.finalPackage hm.home.packages
      && !builtins.elem llms.codex.package c.environment.systemPackages
      && providers.codex.enabled
      && providers.codex.config.homePath == hm.home.sessionVariables.CODEX_HOME
      && providers.claudeAgent.enabled
      && providers.claudeAgent.config.homePath == hm.home.sessionVariables.CLAUDE_CONFIG_DIR
      && !providers.pi.enabled
      && !providers.antigravity.enabled
      && !(llms.t3.settings ? storageCleanup)
      && !(llms.codex.settings ? approval_policy)
      && !(llms.claude.settings ? editorMode)
      && !llms.pi.enable
      && !builtins.elem "codex-direct" packageNames
      && !builtins.elem "claude-direct" packageNames
      && !builtins.elem "pi" packageNames
      && !builtins.elem "agy" packageNames
      && llms.agents.extraText != ""
      && hm.xdg.configFile."codex/AGENTS.md".text == llms.agents.extraText
      && hm.xdg.configFile."claude/CLAUDE.md".text == llms.agents.extraText
      && hm.systemd.user.sessionVariables.CODEX_HOME == hm.home.sessionVariables.CODEX_HOME
      && hm.systemd.user.sessionVariables.CLAUDE_CONFIG_DIR == hm.home.sessionVariables.CLAUDE_CONFIG_DIR
      && lib.any (lib.hasSuffix "plugin add skills@viki-skills") hm.systemd.user.services.laptop-admin-update.Service.ExecStart;
    t3 =
      let
        llms = c.modules.dev.llms;
        inherit (llms) t3;
        package = lib.findFirst (p: p ? providerPackages) null hm.home.packages;
      in
      !t3.enable
      && t3.desktop.enable
      &&
        package.providerPackages == [
          llms.codex.finalPackage
          llms.claude.finalPackage
        ]
      && t3.tailscaleServePort == null
      && lib.hasInfix "T3CODE_PORT=3774 " hm.xdg.desktopEntries.t3code.exec
      && lib.hasSuffix "serve --https=443 http://127.0.0.1:3774" c.systemd.services.t3-desktop-serve.serviceConfig.ExecStart
      && !t3.startAtBoot
      && !builtins.elem "--operator=${family}" c.services.tailscale.extraSetFlags
      && !(hm.systemd.user.services ? t3code)
      && !(hm.home.activation ? t3codeSettings)
      && hm.home.sessionVariables.T3CODE_HOME == "${hm.xdg.configHome}/t3-desktop"
      && lib.hasInfix "T3CODE_HOME=${hm.xdg.configHome}/t3-desktop" hm.xdg.desktopEntries.t3code.exec
      && lib.hasInfix "${hm.xdg.configHome}/t3-desktop/userdata/settings.json" hm.home.activation.t3codeDesktopSettings.data;
    userOwnsPlasma =
      !(hm.xdg.configFile ? "kdeglobals")
      && !(hm.xdg.configFile ? "plasma-org.kde.plasma.desktop-appletsrc");
    witt =
      existing "witt"
      && nixosConfigurations.witt.config.services.displayManager.sddm.settings.Users.MinimumUid == 99999;
    quine = existing "quine";
  };
in
assert lib.assertMsg (lib.all (x: x) (
  builtins.attrValues checks
)) "Family desktop policy failed: ${builtins.toJSON checks}";
checks

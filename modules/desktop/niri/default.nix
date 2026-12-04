{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
with lib;
let
  cfg = config.modules.desktop.niri;
  plasmaApplicationMenuData = pkgs.runCommand "plasma-application-menu-data" { } ''
    mkdir -p "$out/etc/xdg/menus" "$out/share/desktop-directories"

    ln -s ${pkgs.kdePackages.plasma-workspace}/etc/xdg/menus/plasma-applications.menu \
      "$out/etc/xdg/menus/plasma-applications.menu"

    ln -s ${pkgs.kdePackages.plasma-workspace}/share/desktop-directories/* \
      "$out/share/desktop-directories/"
  '';

  niri-emacs = pkgs.writeScriptBin "niri-emacs" ''
    if [[ $(niri msg --json focused-window | jq -r .app_id) == "emacs" ]]; then
        command="(my/emacs-niri-integration \"$@\")"
        echo "emacs -> $command" >> ~/emacs-wm.log
        emacsclient -e "$command" >> ~/emacs-wm.log
    else
        echo "niri -> $@" >> ~/emacs-wm.log
        niri msg action "$@"
    fi
  '';
  extraIncludesText = lib.concatMapStringsSep "\n" (name: ''include "${name}"'') (
    lib.attrNames cfg.extraIncludes ++ lib.optional config.modules.editors.emacs.enable "emacs.kdl"
  );
  inherit (pkgs) niri;
  #inherit (inputs.niri.packages.${pkgs.stdenv.hostPlatform.system}) niri;
in
{
  options.modules.desktop.niri = {
    enable = lib.mkEnableOption "Enable Niri";
    extraIncludes = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      description = "Additional KDL files to include. Keys are filenames, values are file contents.";
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.enable && !config.modules.desktop.kde.enable;
        message = "My niri config is mutually exclusive with KDE Plasma";
      }
    ];
    programs.niri.enable = true;
    programs.niri.package = niri;
    programs.niri.useNautilus = false;
    environment.etc."nvidia/nvidia-application-profiles-rc.d/50-limit-free-buffer-pool-in-wayland-compositors.json".text =
      # ref: https://github.com/YaLTeR/niri/wiki/Nvidia
      ''
        {"rules": [{"pattern": {"feature": "procname", "matches": "niri"}, "profile": "Limit Free Buffer Pool On Wayland Compositors"}],
         "profiles": [{"name": "Limit Free Buffer Pool On Wayland Compositors", "settings": [{"key": "GLVidHeapReuseRatio", "value": 0}]}]}
      '';
    myhm = {
      home.packages = with pkgs; [
        # Niri v25.08 will create X11 sockets on disk, export $DISPLAY, and spawn `xwayland-satellite` on-demand when an X11 client connects
        xwayland-satellite
        fuzzel
        cast-pick
        inputs.niri-scratchpad.packages.${pkgs.stdenv.hostPlatform.system}.niri-scratchpad
      ];
      xdg.configFile = {
        "niri/config.kdl" = {
          source = pkgs.replaceVars ./config.kdl {
            extraIncludes = extraIncludesText;
          };
        };
      }
      // lib.mapAttrs' (name: value: lib.nameValuePair "niri/${name}" value) (
        lib.genAttrs [ "outputs.kdl" "rules.kdl" "binds.kdl" ] (f: {
          source = ./${f};
        })
      )
      // lib.mapAttrs' (name: text: lib.nameValuePair "niri/${name}" { inherit text; }) cfg.extraIncludes
      // lib.optionalAttrs config.modules.editors.emacs.enable {
        "niri/emacs.kdl" = {
          source = pkgs.replaceVars ./emacs.kdl {
            emacsWM = "${niri-emacs}/bin/niri-emacs";
          };
        };
      };

      services.swayidle =
        let
          idleTimeout = 500;
        in
        {
          enable = true;
          timeouts = [
            {
              timeout = idleTimeout;
              # mark desktop as idle
              command = ''${pkgs.coreutils}/bin/touch "$XDG_RUNTIME_DIR/desktop-idle"'';
              # clear idle flag on user activity
              resumeCommand = ''${pkgs.coreutils}/bin/rm -f "$XDG_RUNTIME_DIR/desktop-idle"'';
            }
            {
              timeout = idleTimeout;
              command = "${niri}/bin/niri msg action power-off-monitors";
            }
          ];
        };

    };
    #environment.sessionVariables = {
    #  QT_QPA_PLATFORM = "wayland";
    #  QT_QPA_PLATFORMTHEME = "qt6ct";
    #  QT_QPA_PLATFORMTHEME_QT6 = "qt6ct";
    #};
    security.pam.services = {
      #login.kwallet = {
      #  enable = true;
      #  package = pkgs.kdePackages.kwallet-pam;
      #};
      kde = {
        allowNullPassword = true;
        kwallet = {
          enable = true;
          package = pkgs.kdePackages.kwallet-pam;
        };
        # "kde" must not have fingerprint authentication otherwise it can block password login.
        # See https://github.com/NixOS/nixpkgs/issues/239770 and https://invent.kde.org/plasma/kscreenlocker/-/merge_requests/163.
        fprintAuth = false;
        p11Auth = false;
      };
    };
    # Pass the graphical session environment to the wallet started by PAM.
    systemd.user.services.plasma-kwallet-pam = {
      description = "Unlock KWallet from PAM credentials";
      wantedBy = [ "graphical-session.target" ];
      partOf = [ "graphical-session.target" ];
      # Niri imports its display environment before its readiness notification.
      after = [ "niri.service" ];
      serviceConfig = {
        ExecStart = "${pkgs.kdePackages.kwallet-pam}/libexec/pam_kwallet_init";
        Type = "oneshot";
        RemainAfterExit = true;
      };
    };
    environment.sessionVariables = {
      XDG_MENU_PREFIX = "plasma-";
    };
    environment.systemPackages = [
      plasmaApplicationMenuData
      pkgs.kdePackages.kservice
      pkgs.kdePackages.kwallet
      pkgs.kdePackages.kwalletmanager
      pkgs.kdePackages.okular
      pkgs.kdePackages.dolphin
      pkgs.kdePackages.ark
      pkgs.kdePackages.breeze-icons
      pkgs.kdePackages.breeze-gtk
      pkgs.kdePackages.gwenview
      pkgs.qimgv
      pkgs.kdePackages.elisa
      pkgs.kdePackages.dragon
    ];
  };
}

{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.modules.desktop.fonts;
  theme = {
    name = "adw-gtk3-dark";
    package = pkgs.adw-gtk3;
  };
  cursorTheme = {
    name = "Adwaita";
    size = 24;
    package = pkgs.adwaita-icon-theme;
  };
  mkAlias = font: ''
    <alias>
      <family>${font}</family>
      <prefer><family>${cfg.symbols.name}</family></prefer>
    </alias>
  '';

  aliases = builtins.map mkAlias cfg.symbols.fonts;
  aliases' = lib.strings.concatLines aliases;

  # iosevka (ss15 = IBM Plex Mono Style)
  #iosevka-ss15 = pkgs.iosevka-bin.override { variant = "SS15"; };
  #default-mono.pkg = iosevka-ss15;
  #default-mono.name = "Iosevka SS15";
  #default-mono.term = "Iosevka Term SS15";

  # monaspace
  # note(2026-04): i evaluated monaspace as a mono font, in gernaly i like the glyphs and ligatures
  #                however, it is much much to wide, needlessly increasing col width. there's an open issue about this maybe someday it will be fixed0
  #                ref: https://github.com/githubnext/monaspace/issues/22
  #default-mono.pkg = pkgs.monaspace;
  #default-mono.name = "Monaspace Neon";
  #default-mono.term = "Monaspace Neon";

  # ramsevka, my custom iosevka build
  ramsevka = inputs.ramsevka.packages.${pkgs.stdenv.hostPlatform.system};
  default-mono.pkg = ramsevka.ramsevka-full;
  default-mono.name = "Ramsevka Mono";
  default-mono.term = "Ramsevka Term";
  inherit (ramsevka) iosevka-etoile;
  inherit (ramsevka) iosevka-aile;
in
{

  options.modules.desktop.fonts = {
    enable = lib.mkEnableOption "Enable fonts";
    packages = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [ iosevka-etoile ];
    };
    serif = {
      name = lib.mkOption {
        type = lib.types.str;
        #default = "Noto Serif";
        default = "Iosevka Etoile";
      };
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.noto-fonts;
      };
      size = lib.mkOption {
        type = lib.types.float;
        default = 12.0;
      };
    };
    sans = {
      name = lib.mkOption {
        type = lib.types.str;
        #default = "Noto Sans";
        default = "Iosevka Aile";
      };
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.noto-fonts;
      };
      size = lib.mkOption {
        type = lib.types.float;
        default = 12.0;
      };
    };
    emoji = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "Noto Color Emoji";
      };
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.noto-fonts-color-emoji;
      };
      size = lib.mkOption {
        type = lib.types.float;
        default = 12.0;
      };
    };
    mono = {
      name = lib.mkOption {
        type = lib.types.str;
        default = default-mono.name;
      };
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = default-mono.pkg;
      };
      size = lib.mkOption {
        type = lib.types.float;
        default = 12.0;
      };
    };
    terminal = {
      name = lib.mkOption {
        type = lib.types.str;
        default = default-mono.term;
      };
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = default-mono.pkg;
      };
      size = lib.mkOption {
        type = lib.types.float;
        default = 12.0;
      };
    };

    symbols = {
      name = lib.mkOption {
        type = lib.types.str;
        default = "Symbols Nerd Font";
      };
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = pkgs.nerd-fonts.symbols-only;
      };
      fonts = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        example = [
          "Fira Code"
          "Fira Code,Fira Code Light"
        ];
        description = ''
          Fonts to enable Nerd Fonts symbols for.
        '';
      };
    };
  };
  config = lib.mkIf cfg.enable {

    fonts = {
      packages = [
        cfg.sans.package
        cfg.serif.package
        cfg.mono.package
        cfg.terminal.package
        cfg.emoji.package
        cfg.symbols.package
        theme.package
        cursorTheme.package
        pkgs.unscii
        iosevka-etoile
        iosevka-aile
        pkgs.iosevka-bin
      ]
      ++ cfg.packages;

      fontDir.enable = true;

      fontconfig = {
        defaultFonts = {
          serif = [ cfg.serif.name ];
          sansSerif = [ cfg.sans.name ];
          monospace = [ cfg.mono.name ];
          emoji = [ cfg.emoji.name ];
        };

        localConf = ''
          <?xml version="1.0"?>
          <!DOCTYPE fontconfig SYSTEM "fonts.dtd">
          <fontconfig>
            ${aliases'}
          </fontconfig>
        '';
      };
    };
    myhm = _hm: {
      home = {
        sessionVariables = {
          XCURSOR_THEME = cursorTheme.name;
          XCURSOR_SIZE = "${toString cursorTheme.size}";
        };
        pointerCursor = cursorTheme // {
          enable = true;
          gtk.enable = !config.modules.desktop.kde.enable;
        };
        file = {
          ".local/share/themes/${theme.name}" = {
            source = "${theme.package}/share/themes/${theme.name}";
          };
        };
      };

      # https://danklinux.com/docs/dankmaterialshell/application-themes#gtk-applications
      gtk = {
        enable = !config.modules.desktop.kde.enable;
        colorScheme = "dark";
        gtk3.extraConfig = {
          gtk-application-prefer-dark-theme = 1;
        };
        gtk4 = {
          theme = {
            name = "Breeze-Dark";
            package = pkgs.kdePackages.breeze-gtk;
          };
          extraConfig = {
            gtk-application-prefer-dark-theme = 1;
          };
        };
        font = {
          inherit (cfg.sans) package;
          inherit (cfg.sans) name;
          inherit (cfg.sans) size;
        };
      };
      # Keep Qt/KDE theme plugins available without forcing Qt control-panel
      # palette settings into every Qt process. Setting qt.platformTheme.name =
      # "qtct" exports QT_QPA_PLATFORMTHEME=qt5ct, which makes Qt 6 load the
      # qt6ct palette; a dark qt6ct palette conflicts with Dolphin's KDE color
      # scheme and causes mixed dark/light startup rendering.
      qt = lib.mkIf (!config.modules.desktop.kde.enable) {
        enable = true;
        style.package = [
          pkgs.kdePackages.breeze
          pkgs.kdePackages.qtstyleplugin-kvantum
        ];
        # Keep qt.style.name unset: Home Manager exports it as QT_STYLE_OVERRIDE,
        # and QT_STYLE_OVERRIDE=Breeze makes Qt Quick Controls apps (such as
        # ownCloud) try to import a non-existent "Breeze" QML module.
        style.name = null;
        # Keep qt.platformTheme.name unset so Home Manager does not export
        # QT_QPA_PLATFORMTHEME=qt5ct and force the qt6ct palette globally.
        platformTheme.name = null;
      };
      # Use 'dconf-editor' or 'gnome-tweaks' to find options you can change with this.
      dconf.settings = {
        "org/gnome/desktop/interface" = {
          # Fonts used by flakpak (and other things).
          document-font-name = cfg.sans.name;
          #font-name = cfg.sans.name;
          monospace-font-name = cfg.mono.name;
        };
      };
    };
  };
}

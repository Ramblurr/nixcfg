{
  config,
  lib,
  pkgs,
  ...
}:
let
  forge = "git.${config.repo.secrets.global.domain.home}";
  forgeCredentialHelper = pkgs.writeShellScript "git-credential-${forge}" ''
    [ "$1" = get ] || exit 0
    password=$(${lib.getExe config.modules.dev.llms.onepasswordConnect.package} ${lib.escapeShellArg "op://LLM/${forge}/credential"}) || exit 0
    printf 'username=ramblurr\npassword=%s\n' "$password"
  '';
in
{
  #home-manager.sharedModules = [ inputs.plasma-manager.homeManagerModules.plasma-manager ];
  myhm = _: {
    programs.git.settings.credential."https://${forge}".helper = [
      ""
      "${forgeCredentialHelper}"
    ];

    # Starship prompt color - something very different to distinguish it from my main workstation
    programs.starship.settings = pkgs.lib.importTOML ./gruvbox-rainbow.toml;

    # Make certain user services happy
    # https://github.com/nix-community/home-manager/issues/2064
    systemd.user.targets.tray = {
      Unit = {
        Description = "Home Manager System Tray";
        Requires = [ "graphical-session-pre.target" ];
      };
    };

    # Apps, apps, apps
    home.packages = with pkgs; [
      appimage-run
      musescore
      pavucontrol
      brightnessctl
      meld
      gimp
      pdfarranger
      qpwgraph # pipewire wiring gui tool
      easyeffects # pipewire eq
    ];

  }; # end home manager
}

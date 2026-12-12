let
  inherit (import ../../config/moot-lan.nix) nodes;
in
{
  modules.services = {
    mootGitFront.enable = true;
    mootLanFronts.git = {
      hostname = nodes.homeGit;
      tag = "tag:moot-home-git";
      authKey = "op://home-ops-prod/moot-home-git/auth-key";
      nodeUsers = {
        tag = "tag:moot-homestead";
        names = [ "homestead" ];
      };
    };
  };
}

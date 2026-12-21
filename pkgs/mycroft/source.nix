{ fetchgit }:
let
  rev = "472171be70b7ea357ee94a4e036a0adeeef22696";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-xuXMV6VAbLllDjRcGSycsnjxjapH/yyHNFHUdLnAbRg=";
  };
}

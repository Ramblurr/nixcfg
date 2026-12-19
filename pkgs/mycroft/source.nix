{ fetchgit }:
let
  rev = "e0eb00a6c9d91c3fa3a14b64c1cb8e14cf3462bc";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-zXthQr0R+TTac8XuIrTvgwyoBHqYX/dOO5f5wPfh91I=";
  };
}

{ fetchgit }:
let
  rev = "06deaaf248e6f16bf69e98982ae59249a3c1d394";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-4puX+YftiZTFOb/oyDVS8NOoA7g2yP6nfSnd3iA8Dy8=";
  };
}

{ fetchgit }:
let
  rev = "7a6342195bc3da75d49a75061e4145f1a43d92c6";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-p1VWdwdeXsfRpUWK3D2nB3Wqi6WnRdRi0K0Bza/Dd0k=";
  };
}

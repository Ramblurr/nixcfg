{ fetchgit }:
let
  rev = "0890287c9f4563a932ec0d47da0a7f5d450946d2";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-uy3mSvMF+xYvWdx6TcldpCnt1fGP/EHVeI6G4PN82S4=";
  };
}

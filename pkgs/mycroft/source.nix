{ fetchgit }:
let
  rev = "32a7d4a5052868bf986e1294fc9226dd572bcef5";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-wGjeqQ+5r7I0uf2N2HomDLEHFxtT+WfaUIPPSPVzE6w=";
  };
}

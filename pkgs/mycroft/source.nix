{ fetchgit }:
let
  rev = "28a8e98f80d4779c0a3f98aa4b4d258f10a2ce15";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-LHeAwLUBcN0vZHiSAOcQOtZp4/MUzd42onQY1pueVPI=";
  };
}

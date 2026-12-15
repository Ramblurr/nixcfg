{ fetchgit }:
let
  rev = "1183157506362d497b793c3308709776997cb909";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-F7LSlPFgOtbPNEfd9ZmigF+Sosi5FegirFWc3G9umTg=";
  };
}

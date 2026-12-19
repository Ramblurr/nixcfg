{ fetchgit }:
let
  rev = "a68ef64b0252607cadfa80b1314be52cd1eaf714";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-3o0zEX8kb0UFU5QoqUTFuRsEiikBUttAepZxan1curg=";
  };
}

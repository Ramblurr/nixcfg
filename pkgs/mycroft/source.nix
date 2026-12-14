{ fetchgit }:
let
  rev = "b75f77afd2fb020d2a37c35613d50fba5e675606";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-dtJ6DUWcTjJ/zIG20FibykMIG1apyKlMvQP9yleGDMQ=";
  };
}

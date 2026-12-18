{ fetchgit }:
let
  rev = "f68118fd67d55b16970523ce4b3aba6a988682ca";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-AdwSQMhX48gTqRnQJM3zU4n6n3DOUxaCRnVkJWNHFKA=";
  };
}

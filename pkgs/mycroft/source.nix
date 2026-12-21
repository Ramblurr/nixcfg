{ fetchgit }:
let
  rev = "585af565751d55bd0fc0db4a83eecaf66b2bfd66";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-LWAgOEE5FBJK8+cMvrKHuT4OB5bnv94muvOkqejFZSk=";
  };
}

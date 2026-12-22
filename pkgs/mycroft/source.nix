{ fetchgit }:
let
  rev = "95278222c32b2d91c361ad820ba749c9cf4d82d2";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-kJQcQZw5/QW6B8+alf31571AohdZnPwXLhMZkasnlLs=";
  };
}

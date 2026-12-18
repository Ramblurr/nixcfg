{ fetchgit }:
let
  rev = "cb7a7b67f4745ea718355368ab3de8d442538df4";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-7s0S8nHQEv0xfx5K/DD9OTCU+7KwkDC/fLy9NoN7R90=";
  };
}

{ fetchgit }:
let
  rev = "b593d7fe7f05f2c8fe415de4a983021e03e1603d";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-3iWXl/2opipaeQSmFfm3WzMNvz0usU3ToftZETZaJsk=";
  };
}

{ fetchgit }:
let
  rev = "cb6ce14e19ccc4503796014768ba67eac9592eb8";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-+uMtD2x1/XJ5ntfzZ7IYI+78I8gr4a41jF6MEh9pV+U=";
  };
}

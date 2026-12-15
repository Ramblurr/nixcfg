{ fetchgit }:
let
  rev = "0e67ca121da7c355324727b80687f7699113c0d9";
in
{
  inherit rev;
  version = "0.1.0";
  src = fetchgit {
    url = "https://git.outskirtslabs.com/ramblurr/mycroft.git";
    inherit rev;
    hash = "sha256-GtIotyooStHmDCDCLn4AH/b7vtzpjeUAEtobSJ7DGsc=";
  };
}

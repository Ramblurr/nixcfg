{ fetchFromGitHub, rustPlatform }:
finalAttrs: _: {
  version = "3.0.0";
  src = fetchFromGitHub {
    owner = "pimalaya";
    repo = "himalaya";
    tag = "v${finalAttrs.version}";
    hash = "sha256-cFWCnXgFFQ8ciyhGhJXRKaOvCRBDtuUMBjZSsgLAQio=";
  };
  cargoDeps = rustPlatform.fetchCargoVendor {
    inherit (finalAttrs) pname version src;
    hash = "sha256-uMdU0l5A/BYPNyJt1Oh2MH+0xTxwwpZ9W6u/mH8a+Zk=";
  };
  checkFlags = [ "--skip=an_attachment_download_checks_its_ids_first_and_cuts_long_names" ];
}

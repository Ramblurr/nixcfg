{
  git,
  nix,
  nix-update,
  pkgs-lib,
  terraform-providers,
}:
(terraform-providers.mkProvider {
  owner = "timofurrer";
  repo = "terraform-provider-desec";
  rev = "v0.8.1";
  hash = "sha256-YmgxanXLunmLFuXdCCZ+qgwys5C+6I6FctB0q8IKgU8=";
  vendorHash = "sha256-xf0/NB18q2kuTRPt3Kj5T4sQJ42IKIFz+84WIAUWpO8=";
  homepage = "https://registry.terraform.io/providers/timofurrer/desec";
  provider-source-address = "registry.terraform.io/timofurrer/desec";
  spdx = "MPL-2.0";
}).overrideAttrs
  (old: {
    passthru = old.passthru // {
      updateScript = pkgs-lib.writeUpdateScript {
        packageToUpdate = "terraform-provider-desec";
        utils = [
          git
          nix
          nix-update
        ];
        script = ./update.bb;
      };
    };
  })

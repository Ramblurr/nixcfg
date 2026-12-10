{
  fetchFromGitHub,
  lib,
  stdenvNoCC,
}:
stdenvNoCC.mkDerivation {
  pname = "pi-subq";
  version = "0.1.0-unstable-2026-12-10";

  src = fetchFromGitHub {
    owner = "Ramblurr";
    repo = "pi-extensions";
    rev = "f6da5eaa640f6e44066bb5b2b52f0f6b11beab2f";
    hash = "sha256-Y2vQQ1FfxECx3MkTPqM/SNBfgtCNcPK1BUQeL/mhaP0=";
  };
  sourceRoot = "source/pi-subq";

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    cp -r . "$out"
    runHook postInstall
  '';

  meta = {
    description = "SubQ provider extension for Pi";
    homepage = "https://github.com/Ramblurr/pi-extensions";
    platforms = lib.platforms.all;
  };
}

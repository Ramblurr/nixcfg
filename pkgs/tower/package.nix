{
  lib,
  stdenvNoCC,
  babashka,
  coreutils,
  fetchFromGitHub,
  git,
  makeWrapper,
  nix,
}:
let
  charm = fetchFromGitHub {
    owner = "TimoKramer";
    repo = "charm.clj";
    rev = "2116edb562624f726348380f893b0df5be77cd26";
    hash = "sha256-JtYcZfKty2CdF+f9vmFiWG/gmEu0ToWQ16iFiIrTOsA=";
  };
  deploySrc = lib.fileset.toSource {
    root = ../deploy;
    fileset = ../deploy/src;
  };
in
stdenvNoCC.mkDerivation {
  pname = "tower";
  version = "0.1.0";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = ./src;
  };
  nativeBuildInputs = [ makeWrapper ];
  dontConfigure = true;
  dontBuild = true;
  installPhase = ''
    runHook preInstall
    mkdir -p "$out/share"
    cp -r src "$out/share/tower"
    makeWrapper ${babashka}/bin/bb "$out/bin/tower" \
      --suffix PATH : ${
        lib.makeBinPath [
          coreutils
          git
          nix
        ]
      } \
      --add-flags "--config /dev/null --classpath $out/share/tower:${deploySrc}/src:${charm}/src -m nixcfg.tower.main"
    runHook postInstall
  '';
  passthru = { inherit charm deploySrc; };
  meta = {
    description = "Fleet state service and terminal dashboard";
    mainProgram = "tower";
    platforms = lib.platforms.linux;
  };
}

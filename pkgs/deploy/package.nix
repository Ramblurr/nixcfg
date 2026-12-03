{
  lib,
  stdenvNoCC,
  babashka,
  bash,
  coreutils,
  git,
  makeWrapper,
  nix,
  openssh,
  util-linux,
}:
stdenvNoCC.mkDerivation {
  pname = "fleet-deploy";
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
    cp -r src "$out/share/fleet-deploy"
    makeWrapper ${babashka}/bin/bb "$out/bin/deploy" \
      --suffix PATH : ${
        lib.makeBinPath [
          bash
          coreutils
          git
          nix
          openssh
          util-linux
        ]
      } \
      --set DEPLOY_PROGRAM "$out/bin/deploy" \
      --add-flags "--config /dev/null --classpath $out/share/fleet-deploy -m nixcfg.deploy.main"
    runHook postInstall
  '';
  meta = {
    description = "Deploy NixOS hosts and MicroVM guests of the fleet";
    mainProgram = "deploy";
    platforms = lib.platforms.linux;
  };
}

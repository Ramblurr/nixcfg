{
  lib,
  stdenvNoCC,
  babashka,
  git,
  makeWrapper,
}:
stdenvNoCC.mkDerivation {
  pname = "land";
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
    cp -r src "$out/share/land"
    makeWrapper ${babashka}/bin/bb "$out/bin/land" \
      --suffix PATH : ${lib.makeBinPath [ git ]} \
      --add-flags "--config /dev/null --classpath $out/share/land -m nixcfg.land.main"
    runHook postInstall
  '';
  meta = {
    description = "Land the commits of the current branch through the land queue";
    mainProgram = "land";
    platforms = lib.platforms.linux;
  };
}

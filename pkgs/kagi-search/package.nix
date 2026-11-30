{
  lib,
  stdenvNoCC,
  babashka,
  makeWrapper,
}:
stdenvNoCC.mkDerivation {
  pname = "kagi-search";
  version = "0.1.0";
  src = lib.fileset.toSource {
    root = ../..;
    fileset = lib.fileset.unions [
      ./kagi-search.clj
      ../../tests/kagi-search_test.clj
    ];
  };
  nativeBuildInputs = [ makeWrapper ];
  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    install -Dm644 pkgs/kagi-search/kagi-search.clj "$out/share/kagi-search/kagi-search.clj"
    makeWrapper ${lib.getExe babashka} "$out/bin/kagi-search" \
      --add-flags "$out/share/kagi-search/kagi-search.clj"
    runHook postInstall
  '';

  doInstallCheck = true;
  nativeInstallCheckInputs = [ babashka ];
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME="$TMPDIR"
    bb tests/kagi-search_test.clj
    runHook postInstallCheck
  '';

  meta = {
    description = "SearXNG-compatible JSON search over the Kagi Search API, with optional LLM summaries";
    mainProgram = "kagi-search";
    platforms = lib.platforms.linux;
  };
}

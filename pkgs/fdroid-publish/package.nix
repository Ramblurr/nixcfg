{
  lib,
  stdenvNoCC,
  makeWrapper,
  python3,
  fdroidserver,
  apksigner,
  jdk_headless,
  rsync,
  repoUrl ? null,
  repoName ? "Household",
}:
let
  python = python3.withPackages (ps: [ (ps.toPythonModule fdroidserver) ]);
in
stdenvNoCC.mkDerivation {
  pname = "fdroid-publish";
  version = "0.1.0";
  src = ./fdroid_publish.py;
  dontUnpack = true;
  nativeBuildInputs = [ makeWrapper ];
  installPhase = ''
    runHook preInstall
    install -Dm644 $src $out/libexec/fdroid_publish.py
    makeWrapper ${python.interpreter} $out/bin/fdroid-publish \
      --add-flags "-I $out/libexec/fdroid_publish.py" \
      --set FDROID_PUBLISH_REPO_NAME ${lib.escapeShellArg repoName} \
      --prefix PATH : ${
        lib.makeBinPath [
          fdroidserver
          apksigner
          jdk_headless
          rsync
        ]
      } ${lib.optionalString (repoUrl != null) "--set-default FDROID_PUBLISH_REPO_URL ${repoUrl}"}
    runHook postInstall
  '';
  meta = {
    description = "Publish signed APKs to a private F-Droid repository over SSH";
    license = lib.licenses.mit;
    mainProgram = "fdroid-publish";
  };
}

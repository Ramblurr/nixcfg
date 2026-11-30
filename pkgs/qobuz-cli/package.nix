{
  lib,
  buildNpmPackage,
  fetchFromGitHub,
  nodejs,
}:
buildNpmPackage (finalAttrs: {
  pname = "qobuz-cli";
  version = "1.1.1";

  src = fetchFromGitHub {
    owner = "kud";
    repo = "qobuz-cli";
    tag = "v${finalAttrs.version}";
    hash = "sha256-0v07LJ9Pn39D7ejLE6kwJ1NyXMGGoRsKkaReMzYQe2o=";
  };

  npmDepsHash = "sha256-cYzTN25A+CpI81fXU1ffsn8AFOfoSRZe/jSUA0tBJPM=";
  inherit nodejs;
  env.npm_config_ignore_scripts = "true";
  npmRebuildFlags = [ "--ignore-scripts" ];

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/qobuz" --help | grep -F 'search'
    runHook postInstallCheck
  '';

  meta = {
    description = "Command-line interface and TUI for Qobuz";
    homepage = "https://github.com/kud/qobuz-cli";
    license = lib.licenses.mit;
    mainProgram = "qobuz";
    platforms = lib.platforms.unix;
  };
})

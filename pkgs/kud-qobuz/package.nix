{
  lib,
  buildNpmPackage,
  fetchFromGitHub,
  nodejs,
}:
buildNpmPackage {
  pname = "kud-qobuz";
  version = "0.6.0-unstable-2026-11-30";

  src = fetchFromGitHub {
    owner = "Ramblurr";
    repo = "qobuz";
    rev = "0ced2ac255c40fa00e5067039bf71c99a30808a6";
    hash = "sha256-6WQOA56Gs+PxCY2tL+z71Sbss7pXPSPDPH3IvfEdMao=";
  };

  npmDepsHash = "sha256-zDPzpkwvPp7t34VWO1M3el4x2o3/xxjf+TV5iz1V9/o=";
  inherit nodejs;
  env.npm_config_ignore_scripts = "true";
  npmRebuildFlags = [ "--ignore-scripts" ];

  meta = {
    description = "Qobuz API client library used by qobuz-cli and mcp-qobuz";
    homepage = "https://github.com/kud/qobuz";
    license = lib.licenses.mit;
    platforms = lib.platforms.unix;
  };
}

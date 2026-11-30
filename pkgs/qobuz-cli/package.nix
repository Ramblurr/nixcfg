{
  lib,
  buildNpmPackage,
  stdenv,
  fetchFromGitHub,
  nodejs,
  makeWrapper,
  libsecret,
  kud-qobuz,
}:
buildNpmPackage {
  pname = "qobuz-cli";
  version = "1.1.1-unstable-2026-11-30";

  src = fetchFromGitHub {
    owner = "Ramblurr";
    repo = "qobuz-cli";
    rev = "20838611dd55a2d3f2ea027dae8724d11f1a3e3e";
    hash = "sha256-Baf3tWVf/qQmQwUfVq5XQosy9hKyo4on1DuHHKQOZvI=";
  };

  npmDepsHash = "sha256-cYzTN25A+CpI81fXU1ffsn8AFOfoSRZe/jSUA0tBJPM=";
  inherit nodejs;
  env.npm_config_ignore_scripts = "true";
  npmRebuildFlags = [ "--ignore-scripts" ];

  nativeBuildInputs = [ makeWrapper ];

  postInstall = ''
    rm -rf "$out/lib/node_modules/@kud/qobuz-cli/node_modules/@kud/qobuz"
    ln -s ${kud-qobuz}/lib/node_modules/@kud/qobuz "$out/lib/node_modules/@kud/qobuz-cli/node_modules/@kud/qobuz"
  ''
  + lib.optionalString stdenv.hostPlatform.isLinux ''
    wrapProgram "$out/bin/qobuz" --prefix PATH : ${lib.makeBinPath [ libsecret ]}
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/qobuz" --help | grep -F 'search'
  ''
  + lib.optionalString stdenv.hostPlatform.isLinux ''
    output=$(HOME="$TMPDIR" "$out/bin/qobuz" search check 2>&1 || true)
    grep -F 'Could not reach the Secret Service (secret-tool:' <<< "$output"
  ''
  + ''
    runHook postInstallCheck
  '';

  meta = {
    description = "Command-line interface and TUI for Qobuz";
    homepage = "https://github.com/kud/qobuz-cli";
    license = lib.licenses.mit;
    mainProgram = "qobuz";
    platforms = lib.platforms.unix;
  };
}

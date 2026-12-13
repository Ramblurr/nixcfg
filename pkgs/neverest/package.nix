{
  buildFeatures ? [ ],
  buildNoDefaultFeatures ? false,
  fetchFromGitHub,
  installManPages ? stdenv.buildPlatform.canExecute stdenv.hostPlatform,
  installShellCompletions ? stdenv.buildPlatform.canExecute stdenv.hostPlatform,
  installShellFiles,
  lib,
  openssl,
  pkg-config,
  rustPlatform,
  sqlite,
  stdenv,
}:
rustPlatform.buildRustPackage (finalAttrs: {
  inherit buildFeatures buildNoDefaultFeatures;

  pname = "neverest";
  version = "1.0.0";

  src = fetchFromGitHub {
    owner = "pimalaya";
    repo = "neverest";
    tag = "v${finalAttrs.version}";
    hash = "sha256-h5cISmgzlFOE7YfxVCMBpCZEdPbMZmkQlWCa0q2qHfA=";
  };

  cargoHash = "sha256-cXSC+Av4YjyFGztUsbDzpMLxB1j/7iIud2+tc2Boduo=";

  env.OPENSSL_NO_VENDOR = 1;

  nativeBuildInputs = [
    pkg-config
  ]
  ++ lib.optional (installManPages || installShellCompletions) installShellFiles;

  buildInputs = [ sqlite ] ++ lib.optional (lib.elem "native-tls" buildFeatures) openssl;

  cargoTestFlags = [ "--bins" ];

  postInstall =
    lib.optionalString installManPages ''
      mkdir -p $out/share/man
      $out/bin/neverest manual -d $out/share/man
      installManPage $out/share/man/*
    ''
    + lib.optionalString installShellCompletions ''
      mkdir -p $out/share/completions
      $out/bin/neverest completion -d $out/share/completions bash fish zsh
      installShellCompletion --cmd neverest \
        --bash $out/share/completions/neverest.bash \
        --fish $out/share/completions/neverest.fish \
        --zsh $out/share/completions/_neverest
    '';

  meta = {
    description = "CLI to synchronize, backup and restore emails";
    mainProgram = "neverest";
    homepage = "https://github.com/pimalaya/neverest";
    changelog = "https://github.com/pimalaya/neverest/releases/tag/${finalAttrs.src.tag}";
    license = [
      lib.licenses.asl20
      lib.licenses.mit
    ];
    maintainers = [ lib.maintainers.soywod ];
  };
})

pkgs: guest:
pkgs.runCommand "microvm-install-on-host-prebuilt" { } ''
  mkdir -p "$out/bin"
  sed -e '/nix copy --no-check-sigs/,/\^out"$/d' \
    -e '/--no-link \\$/,+1d' \
    -e '/-o new \\$/{N;c\ln -sfnT ${guest.config.microvm.declaredRunner} new' -e '}' \
    ${guest.config.microvm.deploy.installOnHost}/bin/microvm-install-on-host \
    > "$out/bin/microvm-install-on-host"
  chmod +x "$out/bin/microvm-install-on-host"
  ! grep -E 'nix (copy|build)' "$out/bin/microvm-install-on-host"
  grep -q 'ln -sfnT' "$out/bin/microvm-install-on-host"
''

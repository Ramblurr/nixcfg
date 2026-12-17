{
  lib,
  buildGoModule,
}:
buildGoModule {
  pname = "ts-plug";
  version = "0-unstable-2026-11-21-t3";

  src = ./src;

  vendorHash = "sha256-lYKrlbykwSVr7Suf9Izxqo89NZK/MPwhA03s4vYfkj4=";
  subPackages = [ "cmd/ts-multi-plug" ];

  postInstall = ''
    mv $out/bin/ts-multi-plug $out/bin/ts-plug
  '';

  meta = {
    description = "Expose a local service to a tailnet and proxy local clients into it";
    homepage = "https://github.com/tailscale/ts-plug";
    license = lib.licenses.bsd3;
    mainProgram = "ts-plug";
  };
}

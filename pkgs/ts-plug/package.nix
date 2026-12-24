{
  lib,
  buildGoModule,
}:
buildGoModule {
  pname = "ts-plug";
  version = "0-unstable-2026-11-21-t3";

  src = ./src;

  vendorHash = "sha256-2jjYSCfSLG0x0GpXxhMX7krWT3oHjTZFi1J2tCRUKHs=";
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

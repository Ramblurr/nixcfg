{ lib, ... }:
let
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };
in
{
  imports = [
    ../../modules/services/onepassword-systemd-credentials.nix
    ../../modules/services/moot-lan-fronts.nix
    ../../modules/services/household-swamp.nix
    ../../hosts/debord/household-swamp.nix
    ../../hosts/debord/moot-hindsight.nix
    ../../hosts/debord/microvm-host.nix
  ];
  options = {
    modules.services.hindsight = stub;
    modules.microvm-host = stub;
    modules.impermanence.enable = lib.mkEnableOption "";
    sops = stub;
    repo.secrets = stub;
    site.net = stub;
    environment.persistence = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf (lib.types.listOf lib.types.anything));
      default = { };
    };
  };
  config = {
    networking.hostName = "debord";
    modules.impermanence.enable = true;
    modules.services.hindsight.ports.api = 8888;
    sops.secrets."hindsight/api-key".path = "/run/hindsight-test/api-key";
    repo.secrets.global.domain = {
      home = "example.test";
      tailnet = "example.ts.net";
    };
    site.net.mgmt.hosts4.onepassword-connect = [ "127.0.0.1" ];
  };
}

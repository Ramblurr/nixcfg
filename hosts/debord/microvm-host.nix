{ config, lib, ... }:
let
  swamp = config.modules.services.household-swamp;
in
{
  modules.microvm-host = {
    enable = true;
    baseZfsDataset = "rpool/encrypted/safe/vms/microvms";
  };

  modules.microvm-host.selfDeployedGuests = [ "ward" ];
  systemd.tmpfiles.settings."10-microvm" = {
    "/var/lib/microvms/ward/var".d = {
      user = "root";
      group = "root";
      mode = "0700";
    };
    "/var/lib/microvms/ward/var/lib" = lib.mkForce { };
  };
  modules.services.onepassword-systemd-credentials.microvmOptionalSecrets = lib.optionalAttrs (
    swamp.host == "ward"
  ) { ward = swamp.shareFiles; };
  modules.services.onepassword-systemd-credentials.microvmSecrets.ward = {
    "ca-cert" = "op://mootward/ts-egress-ca/certificate";
    "ca-key" = "op://mootward/ts-egress-ca/private-key";
    "ts-authkey" = "op://mootward/tailscale-bootstrap/ts-egress-authkey";
    "ts-broker-authkey" = "op://mootward/tailscale-bootstrap/ts-broker-authkey";
    "moot-op-connect-token" = "op://mootward/moot-connect-token/credential";
    "cliproxy-authkey" = "op://mootward/tailscale-bootstrap/cliproxy-authkey";
    "cliproxy-management-secret" = "op://mootward/CLIProxyAPI/management-secret-unhashed";
    "cliproxy-client-key" = "op://mootward/CLIProxyAPI/credential";
    "cliproxy-openrouter-key" = "op://mootward/OpenRouter/credential";
    "cliproxy-subq-key" = "op://mootward/Subq/credential";
    "cliproxy-mistral-key" = "op://mootward/Mistral/credential";
  };
}

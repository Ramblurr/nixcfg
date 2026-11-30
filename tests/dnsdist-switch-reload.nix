{ pkgs }:
let
  inherit (pkgs) lib;
  getent = lib.getExe' pkgs.getent "getent";
in
pkgs.testers.runNixOSTest {
  name = "dnsdist-switch-reload";
  nodes.machine = {
    imports = [ ../config/dnsdist-local-resolver.nix ];
    networking.nameservers = [ "127.0.0.1" ];
    services.resolved.enable = false;
    services.dnsdist = {
      enable = true;
      extraConfig = ''
        setSecurityPollSuffix("")
        setLocal("127.0.0.1:53", {})
        addAction(QNameRule("id.example.test"), SpoofAction("192.0.2.10"))
      '';
    };
    systemd.services.idp-client = {
      wantedBy = [ "multi-user.target" ];
      after = [ "dnsdist.service" ];
      reloadIfChanged = true;
      environment.GENERATION = "base";
      serviceConfig = {
        ExecStartPre = "${getent} ahostsv4 id.example.test";
        ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
        ExecReload = "${getent} ahostsv4 id.example.test";
      };
    };
    specialisation.changed.configuration = {
      services.dnsdist.extraConfig = lib.mkAfter "-- changed";
      systemd.services.idp-client.environment.GENERATION = lib.mkForce "changed";
    };
  };

  testScript =
    { nodes, ... }:
    ''
      machine.wait_for_unit("dnsdist.service")
      machine.wait_for_unit("idp-client.service")

      status, output = machine.execute(
          "${nodes.machine.system.build.toplevel}/specialisation/changed/bin/switch-to-configuration test 2>&1"
      )
      print(output)
      assert status == 0, f"switch-to-configuration exited {status}"

      machine.succeed("systemctl is-active dnsdist.service idp-client.service")
      machine.succeed("getent ahostsv4 id.example.test | grep 192.0.2.10")
    '';
}

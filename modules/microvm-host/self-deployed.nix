{
  config,
  lib,
  ...
}:
let
  cfg = config.modules.microvm-host;
  names = cfg.selfDeployedGuests;
  guests = lib.getAttrs names cfg.guests;
  inherit (config.microvm) stateDir;
  instance = {
    overrideStrategy = "asDropin";
    unitConfig.X-StopOnRemoval = false;
    path = lib.mkForce [ ];
  };
  shareDirs =
    name: guest:
    lib.listToAttrs (
      lib.concatMap (
        share:
        let
          source =
            if lib.hasPrefix "/" share.source then share.source else "${stateDir}/${name}/${share.source}";
        in
        lib.optional (source != "/nix/store") (
          lib.nameValuePair source {
            d = {
              user = ":microvm";
              group = ":kvm";
              mode = ":0775";
            };
          }
        )
      ) guest.microvm.shares
    );
in
{
  options.modules.microvm-host.selfDeployedGuests = lib.mkOption {
    type = lib.types.listOf (lib.types.strMatching "[a-z0-9][a-z0-9-]*");
    default = [ ];
    description = ''
      MicroVMs this host runs but neither builds nor installs. The host reads
      each one's configuration from nodes, keeps its host-side units and
      autostarts it, and a host deploy never restarts it. `deploy install`,
      `deploy switch` and `deploy rollback <guest>` manage its runner.

      Each guest's microvm@, microvm-tap-interfaces@, microvm-pci-devices@
      and microvm-virtiofsd@ instances keep a drop-in with
      X-StopOnRemoval=false. Without it, moving a running guest here from
      microvm.vms removes those instances' drop-ins, and the switch stops the
      guest. Removing a guest from this list leaves it running; stop it by
      hand.
    '';
  };

  config = lib.mkIf (cfg.enable && names != [ ]) {
    assertions = [
      {
        assertion = !lib.any (name: config.microvm.vms ? ${name}) names;
        message = "modules.microvm-host.selfDeployedGuests must not also be in microvm.vms.";
      }
    ];

    microvm.autostart = names;

    systemd.tmpfiles.settings."10-microvm" = lib.concatMapAttrs (
      name: guest:
      shareDirs name guest
      // {
        "${stateDir}/${name}".d = {
          user = "microvm";
          group = "kvm";
          mode = "0775";
        };
        "/nix/var/nix/gcroots/microvm/${name}"."L+".argument = "${stateDir}/${name}/current";
        "/nix/var/nix/gcroots/microvm/booted-${name}"."L+".argument = "${stateDir}/${name}/booted";
        "/nix/var/nix/gcroots/microvm/old-${name}"."L+".argument = "${stateDir}/${name}/old";
      }
    ) guests;

    systemd.services =
      lib.concatMapAttrs (
        name: guest:
        let
          runner = guest.microvm.declaredRunner;
          machined = lib.optional runner.registerWithMachined "systemd-machined.service";
        in
        {
          "microvm@${name}" = instance // {
            serviceConfig.Type = if runner.supportsNotifySocket then "notify" else "simple";
            wants = machined;
            after = machined;
          };
          "microvm-tap-interfaces@${name}" = instance;
          "microvm-pci-devices@${name}" = instance;
          "microvm-virtiofsd@${name}" = instance;
        }
      ) guests
      // {
        "microvm-set-booted@".unitConfig.ConditionPathExists = "${stateDir}/%i/current";
      };
  };
}

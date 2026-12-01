{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.microvm-host;
  names = cfg.selfDeployedGuests;
  inherit (config.microvm) stateDir;
  instanceUnits = [
    "microvm"
    "microvm-tap-interfaces"
    "microvm-pci-devices"
    "microvm-virtiofsd"
  ];
  rollback = pkgs.writeShellApplication {
    name = "microvm-rollback";
    runtimeInputs = [
      pkgs.coreutils
      config.systemd.package
    ];
    text = ''
      name=''${1:?usage: microvm-rollback <guest>}
      case "$name" in
        ${lib.concatStringsSep "|" names}) ;;
        *) echo "$name is not a self-deployed guest of this host" >&2; exit 2 ;;
      esac
      cd ${stateDir}/"$name"
      [[ -e old ]] || { echo "$name has no old runner to roll back to" >&2; exit 1; }
      current=$(readlink current)
      previous=$(readlink old)
      ln -sfnT "$previous" current.rollback
      mv -Tf current.rollback current
      ln -sfnT "$current" old.rollback
      mv -Tf old.rollback old
      echo "Restarting $name onto $previous"
      systemctl restart "microvm@$name.service"
    '';
  };
in
{
  options.modules.microvm-host.selfDeployedGuests = lib.mkOption {
    type = lib.types.listOf (lib.types.strMatching "[a-z0-9][a-z0-9-]*");
    default = [ ];
    description = ''
      MicroVMs this host runs but neither builds nor installs. The host keeps
      their host-side units and autostarts them, and a host deploy never
      restarts them. `deploy switch <guest>` installs and activates each one,
      and `microvm-rollback <guest>` on the host restarts it onto its previous
      runner.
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
    environment.systemPackages = [ rollback ];

    systemd.tmpfiles.settings."10-microvm-self-deployed" = lib.mergeAttrsList (
      map (name: {
        "${stateDir}/${name}".d = {
          user = "microvm";
          group = "kvm";
          mode = "0775";
        };
        "/nix/var/nix/gcroots/microvm/${name}"."L+".argument = "${stateDir}/${name}/current";
        "/nix/var/nix/gcroots/microvm/booted-${name}"."L+".argument = "${stateDir}/${name}/booted";
        "/nix/var/nix/gcroots/microvm/old-${name}"."L+".argument = "${stateDir}/${name}/old";
      }) names
    );

    systemd.services = lib.listToAttrs (
      lib.concatMap (
        name:
        map (
          unit:
          lib.nameValuePair "${unit}@${name}" {
            overrideStrategy = "asDropin";
            serviceConfig.X-RestartIfChanged = [
              ""
              false
            ];
            path = lib.mkForce [ ];
          }
        ) instanceUnits
        ++ [
          (lib.nameValuePair "microvm-set-booted@${name}" {
            overrideStrategy = "asDropin";
            unitConfig.ConditionPathExists = "${stateDir}/${name}/current";
          })
        ]
      ) names
    );
  };
}

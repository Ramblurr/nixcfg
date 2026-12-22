{
  config,
  inputs,
  lib,
  nodes,
  pkgs,
  ...
}:

let
  cfg = config.modules.microvm-host;
  registry = import ../../config/microvm-ssh.nix;
  host = registry.${config.networking.hostName} or null;
  identity = "/var/lib/microvm-ssh/id_ed25519";
  upstream = pkgs.callPackage "${inputs.microvm}/pkgs/microvm-command.nix" {
    inherit (config.microvm) stateDir;
  };
  guestConfig =
    name: vm:
    if vm.flake != null then
      vm.flake.nixosConfigurations.${name}.config
    else if vm.evaluatedConfig != null then
      vm.evaluatedConfig.config
    else
      vm.config.config;
  guests =
    lib.mapAttrs guestConfig config.microvm.vms
    // lib.genAttrs cfg.selfDeployedGuests (
      name:
      nodes.${name}.config
        or (throw "modules.microvm-host.selfDeployedGuests names ${name}, which has no configuration in nodes.")
    );
  # Retain upstream routing, but let our strict host-key policy take effect.
  verifiedMicrovm = pkgs.runCommand "microvm-verified-ssh" { } ''
    mkdir -p "$out/bin"
    cp ${upstream}/bin/microvm "$out/bin/microvm"
    chmod u+w "$out/bin/microvm"
    substituteInPlace "$out/bin/microvm" --replace-fail \
      'ssh -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null' 'ssh'
  '';
in
{
  imports = [
    ./macvtap-parents.nix
    ./moot-nodes.nix
    ./moot-viewers.nix
    ./self-deployed.nix
  ];

  options.modules.microvm-host = {
    enable = lib.mkEnableOption "Enable microvm host services (for imperative control!)";
    baseZfsDataset = lib.mkOption {
      type = lib.types.str;
      description = "Base ZFS dataset under which microvm shares are created.";
    };
    guests = lib.mkOption {
      type = lib.types.attrsOf lib.types.raw;
      readOnly = true;
      internal = true;
      default = guests;
      description = ''
        The NixOS configuration of each guest this host runs, keyed by name:
        microvm.vms and selfDeployedGuests. Its names are the host's guest list.
      '';
    };
  };
  config = lib.mkIf cfg.enable {
    modules.motd.units = map (
      name: config.systemd.services."microvm@${name}".name
    ) config.microvm.autostart;
    microvm = {
      host.enable = true;
      # TODO autostart = [ ];
    };

    assertions = lib.optional (host != null) {
      assertion =
        let
          cids = map (guest: guest.cid) (builtins.attrValues host.guests);
        in
        builtins.length cids == builtins.length (lib.unique cids);
      message = "Host-owned MicroVM SSH requires unique VSOCK CIDs on each host.";
    };
    environment.systemPackages = lib.optional (host != null) (lib.hiPrio verifiedMicrovm);
    programs.ssh = lib.mkIf (host != null) {
      extraConfig = lib.mkBefore (
        lib.concatStringsSep "\n" (
          lib.mapAttrsToList (name: guest: ''
            Host vsock/${toString guest.cid} vsock-mux/${config.microvm.stateDir}/${name}/notify.vsock
              User root
              IdentityFile ${identity}
              IdentityAgent none
              IdentitiesOnly yes
              BatchMode yes
              HostKeyAlias microvm-${name}
              StrictHostKeyChecking yes
              UserKnownHostsFile /dev/null
          '') host.guests
        )
      );
      knownHosts = lib.mapAttrs' (
        name: guest:
        lib.nameValuePair "microvm-${name}" {
          hostNames = [ "microvm-${name}" ];
          publicKeyFile = guest.hostKeyFile;
        }
      ) (lib.filterAttrs (_: guest: guest ? hostKeyFile) host.guests);
    };

    # create the state directory for our microvms
    # this doesn't get its own zfs dataset, because the vm shares themselves will
    # be mounted under here
    environment.persistence."/persist".directories = [
      "/var/lib/microvms"
    ]
    ++ lib.optional (host != null) {
      directory = "/var/lib/microvm-ssh";
      user = "root";
      group = "root";
      mode = "0700";
    };
    systemd.tmpfiles.rules = [ "d /persist/var/lib/microvms 0770 microvm kvm" ];

    # allow microvm access to zvol
    users.users.microvm.extraGroups = [ "disk" ];

    # systemd services to ensure the ZFS datasets for the microvms are created
    systemd.services = {
      "microvm-virtiofsd@" = {
        requires = [ "microvm-zfs-datasets@%i.service" ];
      };
      "microvm@" = {
        requires = lib.mkForce [
          "microvm-tap-interfaces@%i.service"
          "microvm-pci-devices@%i.service"
          "microvm-set-booted@%i.service"
          "microvm-zfs-datasets@%i.service"
        ];
        wants = [
          "microvm-macvtap-interfaces@%i.service"
          "microvm-virtiofsd@%i.service"
        ];
        partOf = [
          "microvm-macvtap-interfaces@%i.service"
          "microvm-virtiofsd@%i.service"
        ];
        after = [ "microvm-zfs-datasets@%i.service" ];
      };
      "microvm-zfs-datasets@" = {
        description = "Create ZFS datasets and zvols for MicroVM '%i'";
        before = [
          "microvm-virtiofsd@%i.service"
          "microvm@%i.service"
        ];
        after = [
          "local-fs.target"
          "zfs-datasets.service"
          # The installer supplies current/share/microvm on first boot.
          "install-microvm-%i.service"
        ];
        partOf = [ "microvm@%i.service" ];
        restartIfChanged = false;
        unitConfig.ConditionPathExists = [
          "|/var/lib/microvms/%i/current/share/microvm/virtiofs"
          "|/var/lib/microvms/%i/current/share/microvm/zvols"
        ];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          WorkingDirectory = "/var/lib/microvms/%i";
          SyslogIdentifier = "microvm-zfs-datasets@%i";
        };
        path = [
          pkgs.zfs
          pkgs.util-linux
          pkgs.e2fsprogs
        ];
        scriptArgs = "%i";
        script = # bash
          ''
            shopt -s nullglob
            zfsExists() {
              zfs list $1 >/dev/null 2>/dev/null
            }

            NAME="$1"
            BASE="${cfg.baseZfsDataset}"
            zfsExists $BASE || \
              zfs create $BASE
            zfsExists $BASE/$NAME || \
              zfs create $BASE/$NAME
            for d in current/share/microvm/virtiofs/*; do
              SOURCE=$(cat $d/source)
              TAG=$(basename $d)
              MNT=$SOURCE
              if [[ "$MNT" == /var/lib/microvms/$NAME/* ]]; then
                zfsExists $BASE/$NAME/$TAG || \
                  zfs create -o mountpoint=$MNT $BASE/$NAME/$TAG
              fi
            done

            for d in current/share/microvm/zvols/*; do
              VOL=$(basename "$d")
              SIZE=$(cat "$d/size")
              [[ "$VOL" =~ ^[a-z0-9][a-z0-9-]{0,15}$ ]] || { echo "invalid zvol name: $VOL" >&2; exit 1; }
              [[ "$SIZE" =~ ^[1-9][0-9]*$ ]] || { echo "invalid size for zvol $VOL: $SIZE" >&2; exit 1; }
              ZVOL="$BASE/$NAME/$VOL"
              # volmode=dev keeps the host from scanning guest-written partition tables.
              # Only a zvol this script created carries formatted=false, so an
              # existing zvol is never formatted.
              zfsExists "$ZVOL" || \
                zfs create -s -V "''${SIZE}M" -o volmode=dev -o org.nixcfg:formatted=false "$ZVOL"
              DEV="/dev/zvol/$ZVOL"
              # ZFS creates the device node asynchronously after zfs create returns.
              for _ in $(seq 300); do [ -b "$DEV" ] && break; sleep 0.2; done
              [ -b "$DEV" ] || { echo "zvol device $DEV did not appear" >&2; exit 1; }
              if [[ "$(zfs get -H -o value -s local org.nixcfg:formatted "$ZVOL")" == false ]]; then
                PROBE=0
                blkid -p "$DEV" >/dev/null || PROBE=$?
                case "$PROBE" in
                  2) mkfs.ext4 -q -L "$VOL" "$DEV" ;;
                  # A run interrupted after mkfs leaves its filesystem unrecorded.
                  0)
                    [[ "$(blkid -p -s TYPE -o value "$DEV")" == ext4 && "$(blkid -p -s LABEL -o value "$DEV")" == "$VOL" ]] \
                      || { echo "new zvol $DEV holds an unexpected filesystem; not formatting" >&2; exit 1; }
                    ;;
                  *) echo "blkid on new zvol $DEV exited $PROBE; not formatting" >&2; exit 1 ;;
                esac
                zfs set org.nixcfg:formatted=true "$ZVOL"
              fi
              ln -sfn "$DEV" "$VOL.zvol"
            done
          '';
      };
    }
    # A Moot VM's guest processes could otherwise send sd_notify messages
    # to its host unit over the VSOCK notify relay.
    // lib.concatMapAttrs (
      name: guest:
      lib.optionalAttrs (guest.modules.microvm-guest.mootVm.enable or false) {
        "microvm@${name}" = {
          overrideStrategy = "asDropin";
          serviceConfig = {
            Type = lib.mkForce "simple";
            NotifyAccess = "none";
          };
        };
      }
    ) guests;

    nix.settings = {
      min-free =
        10 # gb
        * 1024
        * 1024
        * 1024;
      max-free =
        20 # gb
        * 1024
        * 1024
        * 1024;
    };
  };
}

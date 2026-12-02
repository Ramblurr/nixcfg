{ pkgs }:
let
  inherit (pkgs) lib;
  resolve = import ../flake/deploy-targets.nix;
  host = name: extra: {
    config = lib.recursiveUpdate {
      nixcfg =
        (lib.evalModules {
          modules = [
            ../modules/deploy.nix
            {
              options.networking.hostName = lib.mkOption { type = lib.types.str; };
              config.networking.hostName = name;
            }
          ];
        }).config.nixcfg;
      system.build.toplevel = pkgs.writeText "${name}-system" "";
    } extra;
  };
  guest = name: extra: {
    config = lib.recursiveUpdate {
      modules.microvm-guest = {
        enable = true;
        host = "addams";
      };
      microvm = {
        hypervisor = "qemu";
        vsock = {
          cid = 4244;
          ssh.enable = true;
        };
        deploy = {
          sshSwitch = pkgs.writeText "${name}-switch" "";
          installOnHost = pkgs.writeText "${name}-install" "";
        };
      };
      networking.hostName = name;
      system.build.toplevel = pkgs.writeText "${name}-system" "";
    } extra;
  };
  configurations = {
    addams = host "addams" {
      nixcfg.deploy = {
        approval = "casey";
        sshAlias = "addams-lan";
      };
      microvm.stateDir = "/var/lib/microvms";
      modules.microvm-host.guests = {
        immich-home = { };
        ward = { };
      };
      programs.ssh.knownHosts = {
        microvm-immich-home = { };
        microvm-ward = { };
      };
    };
    thinkpad1 = host "thinkpad1" { nixcfg.deploy.program = "thinkpad1-tpm-deploy"; };
    dewey = host "dewey" { };
    immich-home = guest "immich-home" { };
    ward = guest "ward" {
      microvm = {
        hypervisor = "cloud-hypervisor";
        deploy.sshSwitch = null;
      };
    };
  };
  targets = resolve configurations;
  hot = builtins.fromJSON targets.immich-home;
  restart = builtins.fromJSON targets.ward;
  dewey = builtins.fromJSON targets.dewey;
  pathsMatch = actual: package: actual.out == package.outPath && actual.drv == package.drvPath;
  acceptsHotGuest = configs: (builtins.tryEval (resolve configs).immich-home).success;
  rejects = update: !(acceptsHotGuest (lib.recursiveUpdate configurations update));
  rejectsWithoutHostOption =
    option:
    !(acceptsHotGuest (
      configurations // { addams.config = builtins.removeAttrs configurations.addams.config [ option ]; }
    ));
in
assert dewey.ssh == "dewey" && dewey.approval == "agent" && dewey.activation == "nixos";
assert hot.machine == "addams" && hot.guest.vsock == "vsock/4244";
assert hot.guest.stateDir == "/var/lib/microvms";
assert pathsMatch hot.system configurations.immich-home.config.system.build.toplevel;
assert pathsMatch hot.guest.switch configurations.immich-home.config.microvm.deploy.sshSwitch;
assert pathsMatch hot.guest.install configurations.immich-home.config.microvm.deploy.installOnHost;
assert restart.guest.vsock == "vsock-mux//var/lib/microvms/ward/notify.vsock";
assert restart.guest.switch == restart.system;
assert pathsMatch restart.guest.install configurations.ward.config.microvm.deploy.installOnHost;
assert
  (resolve (configurations // { unrelated = throw "not requested"; })).immich-home
  == targets.immich-home;
assert rejects { immich-home.config.modules.microvm-guest.host = null; };
assert rejects { immich-home.config.modules.microvm-guest.host = "missing"; };
assert rejects { immich-home.config.modules.microvm-guest.host = "ward"; };
assert rejects { immich-home.config.microvm.vsock.ssh.enable = false; };
assert rejects { immich-home.config.microvm.hypervisor = "unsupported"; };
assert rejects { immich-home.config.networking.hostName = "ward"; };
assert rejectsWithoutHostOption "modules";
assert rejectsWithoutHostOption "programs";
import ./lib/deploy-target-schema.nix { inherit pkgs targets; }

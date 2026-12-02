{ pkgs, targets }:
let
  parsed = builtins.mapAttrs (_: builtins.fromJSON) targets;
  validPaths =
    paths:
    builtins.attrNames paths == [
      "drv"
      "out"
    ]
    && builtins.isString paths.out
    && builtins.isString paths.drv
    && pkgs.lib.hasPrefix "/nix/store/" paths.out
    && pkgs.lib.hasPrefix "/nix/store/" paths.drv
    && pkgs.lib.hasSuffix ".drv" paths.drv;
  validTarget =
    name: target:
    builtins.attrNames target == [
      "activation"
      "approval"
      "guest"
      "kind"
      "machine"
      "name"
      "program"
      "schema"
      "ssh"
      "system"
    ]
    && target.schema == 1
    && target.name == name
    && builtins.elem target.approval [
      "agent"
      "casey"
    ]
    && builtins.isString target.ssh
    && validPaths target.system
    && (
      if target.kind == "guest" then
        parsed.${target.machine}.kind == "host"
        && target.ssh == parsed.${target.machine}.ssh
        && target.approval == parsed.${target.machine}.approval
        && target.program == null
        && builtins.elem target.activation [
          "microvm-hot"
          "microvm-restart"
        ]
        &&
          builtins.attrNames target.guest == [
            "install"
            "stateDir"
            "switch"
            "vsock"
          ]
        && builtins.isString target.guest.vsock
        && builtins.isString target.guest.stateDir
        && validPaths target.guest.switch
        && validPaths target.guest.install
      else
        target.kind == "host"
        && target.machine == name
        && target.guest == null
        && (
          if target.program == null then
            target.activation == "nixos"
          else
            builtins.isString target.program && target.activation == "program"
        )
    );
in
assert pkgs.lib.all (
  name: pkgs.lib.assertMsg (validTarget name parsed.${name}) "Invalid deploy target: ${name}"
) (builtins.attrNames parsed);
assert parsed.addams.approval == "casey" && parsed.addams.ssh == "addams-lan";
assert parsed.thinkpad1.program == "thinkpad1-tpm-deploy";
assert parsed.immich-home.activation == "microvm-hot";
assert parsed.ward.activation == "microvm-restart";
pkgs.runCommand "check-deploy-target-schema" { } "touch $out"

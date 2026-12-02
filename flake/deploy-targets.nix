configurations:
let
  paths = package: {
    out = package.outPath;
    drv = package.drvPath;
  };
in
builtins.mapAttrs (
  name:
  { config, ... }:
  let
    fail = reason: throw "${name}: ${reason}";
    isGuest = config.modules.microvm-guest.enable or false;
    host = config.modules.microvm-guest.host or null;
    machine =
      if !isGuest then
        name
      else if host == null || host == "" then
        fail "guest has no host"
      else
        host;
    machineConfig =
      if !isGuest then
        config
      else
        (configurations.${machine} or (fail "guest host is not exported by this flake")).config;
    vsock =
      if !(config.microvm.vsock.ssh.enable or false) then
        fail "guest deployment requires VSOCK SSH"
      else if !(builtins.hasAttr "microvm-${name}" (machineConfig.programs.ssh.knownHosts or { })) then
        fail "VSOCK deployment requires host-owned SSH configuration and a pinned guest key"
      else if config.microvm.hypervisor == "qemu" then
        "vsock/${toString config.microvm.vsock.cid}"
      else if config.microvm.hypervisor == "cloud-hypervisor" then
        "vsock-mux/${machineConfig.microvm.stateDir}/${name}/notify.vsock"
      else
        fail "unsupported VSOCK deployment hypervisor";
    inherit (machineConfig.nixcfg.deploy) approval;
    ssh = machineConfig.nixcfg.deploy.sshAlias;
    program = if isGuest then null else machineConfig.nixcfg.deploy.program;
    toplevel = config.system.build.toplevel;
    sshSwitch = config.microvm.deploy.sshSwitch or null;
    guest =
      if !isGuest then
        null
      else if machineConfig.modules.microvm-guest.enable or false then
        fail "guest host is itself a guest"
      else if !(builtins.hasAttr name (machineConfig.modules.microvm-host.guests or { })) then
        fail "guest is not registered on ${machine}"
      else if config.networking.hostName != name then
        fail "guest host name must be its name; the engine checks it on every VSOCK read"
      else
        {
          inherit vsock;
          inherit (machineConfig.microvm) stateDir;
          switch = paths (if sshSwitch == null then toplevel else sshSwitch);
          install = paths config.microvm.deploy.installOnHost;
        };
    activation =
      if isGuest then
        if sshSwitch == null then "microvm-restart" else "microvm-hot"
      else if program != null then
        "program"
      else
        "nixos";
  in
  builtins.seq guest (
    builtins.unsafeDiscardStringContext (
      builtins.toJSON {
        schema = 1;
        inherit
          name
          machine
          ssh
          approval
          activation
          program
          guest
          ;
        kind = if isGuest then "guest" else "host";
        system = paths toplevel;
      }
    )
  )
) configurations

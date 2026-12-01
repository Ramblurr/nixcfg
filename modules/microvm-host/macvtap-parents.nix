{
  config,
  lib,
  utils,
  ...
}:
let
  parentLinks =
    _: guest:
    lib.unique (
      map (interface: interface.macvtap.link) (
        builtins.filter (interface: interface.type == "macvtap") guest.microvm.interfaces
      )
    );
  linkDevice = link: "sys-subsystem-net-devices-${utils.escapeSystemdPath link}.device";
in
{
  config = lib.mkIf config.modules.microvm-host.enable {
    systemd.services =
      lib.mapAttrs'
        (
          name: links:
          lib.nameValuePair "microvm-macvtap-interfaces@${name}" {
            overrideStrategy = "asDropin";
            bindsTo = map linkDevice links;
            after = map linkDevice links;
          }
        )
        (
          lib.filterAttrs (_: links: links != [ ]) (
            lib.mapAttrs parentLinks config.modules.microvm-host.guests
          )
        );
  };
}

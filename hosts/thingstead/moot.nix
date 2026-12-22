{ config, lib, ... }:
let
  ward = lib.head config.site.net.svc.hosts4.ward;
  mootforge = lib.head config.site.net.data.hosts4.mootforge;
  mgmt = config.site.net.mgmt.hosts4;
  steads = import ../../config/moot-wrights.nix;
  members = import ../../config/moot-members.nix;
  membersOf = vm: members.${vm} or [ ];
  authKeySocket = config.modules.services.onepassword-systemd-credentials.socketPath;
in
{
  modules.microvm-host = {
    mootNodeUplinks = [
      "mgmt"
      "data"
    ];
    mootNodePeers = [
      {
        address = ward;
        port = 41641;
      }
      {
        address = ward;
        port = 41642;
      }
      {
        address = mootforge;
        port = 41650;
      }
      {
        address = lib.head config.site.net.data.hosts4.mali;
        port = (import ../../config/moot-nix-cache.nix).nodePort;
      }
    ];
    mootNodes = lib.listToAttrs (
      lib.imap0 (
        i: vm:
        lib.nameValuePair vm {
          tap = {
            id = "mw-${vm}";
            hostAddress = "10.77.0.1";
            guestAddress = "10.77.0.2";
          };
          uplink = {
            id = "mn-${vm}";
            hostAddress = "172.31.255.${toString (4 * i + 1)}";
            nodeAddress = "172.31.255.${toString (4 * i + 2)}";
          };
          endpoint =
            if vm == "workstead" then
              {
                address = lib.head mgmt.thingstead;
                port = 41652;
                allowFrom = mgmt.mootforge;
              }
            else
              null;
          authKeyFile = authKeySocket;
          dnsResolver = "1.1.1.1";
          members = lib.listToAttrs (
            map (
              member:
              lib.nameValuePair member.id {
                hostname = member.name;
                authKeyFile = authKeySocket;
                inherit (member) proxyPort t3Port;
                ingressPort = if member.phone then member.splitterPort else member.t3Port;
              }
            ) (membersOf vm)
          );
        }
      ) steads
    );
    mootViewers = lib.concatMapAttrs (
      vm: _:
      let
        enabled = lib.filter (member: member.browserViewer) (membersOf vm);
      in
      lib.optionalAttrs (enabled != [ ]) {
        ${vm} = lib.listToAttrs (
          map (
            member:
            lib.nameValuePair member.id {
              hostname = "${member.name}-browser";
              port = member.viewerPort;
            }
          ) enabled
        );
      }
    ) (lib.genAttrs steads (_: null));
  };

  modules.microvm-host.selfDeployedGuests = steads;

  modules.services.onepassword-systemd-credentials = {
    enable = true;
    consumers = lib.listToAttrs (
      lib.concatMap (
        vm:
        [
          (lib.nameValuePair "moot-node@${vm}" {
            ts-authkey = "op://thingstead/thingstead-bootstrap/${vm}-authkey";
          })
        ]
        ++ map (
          member:
          lib.nameValuePair "moot-node@${vm}-${member.id}" {
            ts-authkey = "op://thingstead/thingstead-bootstrap/${vm}-${member.id}-authkey";
          }
        ) (membersOf vm)
      ) steads
    );
  };
}

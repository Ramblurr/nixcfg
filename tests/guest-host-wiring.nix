{
  configurations,
  guestHosts,
  lib,
  pkgs,
}:
let
  placements = builtins.attrNames guestHosts;
  placementUsesSecretAwareOutput =
    guestName:
    let
      hostName = guestHosts.${guestName};
      guest = configurations.${guestName};
      attachedGuest = configurations.${hostName}.config.modules.microvm-host.guests.${guestName};
    in
    attachedGuest.networking.hostName == guest.config.networking.hostName
    && guest.config.modules.microvm-guest.host == hostName;
  placementHasMacvtapParents =
    guestName:
    let
      hostName = guestHosts.${guestName};
      host = configurations.${hostName}.config;
      attachedGuest = host.modules.microvm-host.guests.${guestName};
      macvtapParents = map (interface: interface.macvtap.link) (
        builtins.filter (interface: interface.type == "macvtap") attachedGuest.microvm.interfaces
      );
      hostNetdevNames = lib.mapAttrsToList (
        _: netdev: netdev.netdevConfig.Name
      ) host.systemd.network.netdevs;
    in
    lib.all (parent: builtins.elem parent hostNetdevNames) macvtapParents;
  placementHasMootNode =
    guestName:
    !(configurations.${guestName}.config.modules.microvm-guest.mootVm.enable or false)
    || (configurations.${guestHosts.${guestName}}.config.modules.microvm-host.mootNodes or { })
      ? ${guestName};
  viewerWiringFailures = lib.concatMap (
    guestName:
    let
      hostName = guestHosts.${guestName};
      guest = configurations.${guestName}.config.modules.microvm-guest or { };
      host = configurations.${hostName}.config.modules.microvm-host or { };
      wrightMembers = guest.mootWright.members or [ ];
      guestGate = guest.mootViewerGate or { };
      guestViewerMembers = lib.listToAttrs (
        map (member: lib.nameValuePair member.id member) (
          lib.filter (member: member.browserViewer or false) wrightMembers
        )
      );
      hostViewers = host.mootViewers.${guestName} or { };
      guestIds = builtins.attrNames guestViewerMembers;
      hostIds = builtins.attrNames hostViewers;
    in
    map (id: "${guestName}: guest enables browserViewer for ${id}, missing host mootViewers entry") (
      lib.filter (id: !(hostViewers ? ${id})) guestIds
    )
    ++ map (id: "${guestName}: host enables mootViewers for ${id}, disabled in guest") (
      lib.filter (id: !(guestViewerMembers ? ${id})) hostIds
    )
    ++ lib.concatMap (
      id:
      let
        gm = guestViewerMembers.${id};
        hv = hostViewers.${id};
        gateMember = guestGate.members.${id} or null;
      in
      lib.optional (hv.port != gm.viewerPort)
        "${guestName}.${id}: host viewer port (${toString hv.port}) disagrees with guest viewerPort (${toString gm.viewerPort})"
      ++ lib.optional (
        hv.authKey == null
      ) "${guestName}.${id}: enabled host viewer requires an explicit dedicated authKey"
      ++ lib.optional (
        !(guestGate.enable or false) || gateMember == null || !(gateMember.enable or false)
      ) "${guestName}.${id}: enabled host viewer requires guest mootViewerGate"
      ++ lib.optional (
        gateMember != null
        && (gateMember.enable or false)
        && (guestGate.tailnet or "") != ""
        && gateMember.viewerHost != "${hv.hostname}.${guestGate.tailnet}"
      ) "${guestName}.${id}: host viewer hostname disagrees with guest mootViewerGate viewerHost"
    ) (lib.filter (id: hostViewers ? ${id}) guestIds)
  ) placements;
  interfaceNameFailures =
    guestName:
    let
      guest = configurations.${guestName}.config;
      interfaceMacs = map (interface: lib.toLower interface.mac) guest.microvm.interfaces;
      renames = lib.filterAttrs (
        _: link: link.linkConfig ? Name && link.matchConfig ? MACAddress
      ) guest.systemd.network.links;
      renamedMacs = lib.mapAttrsToList (_: link: lib.toLower link.matchConfig.MACAddress) renames;
      assignedNames = lib.mapAttrsToList (_: link: link.linkConfig.Name) renames;
      namesFor =
        mac:
        lib.mapAttrsToList (_: link: link.linkConfig.Name) (
          lib.filterAttrs (_: link: lib.toLower link.matchConfig.MACAddress == mac) renames
        );
      hostVlans = lib.listToAttrs (
        lib.mapAttrsToList (_: netdev: lib.nameValuePair netdev.netdevConfig.Name netdev.vlanConfig.Id) (
          lib.filterAttrs (
            _: netdev: netdev.netdevConfig.Kind or null == "vlan"
          ) configurations.${guestHosts.${guestName}}.config.systemd.network.netdevs
        )
      );
      vlanNetworks =
        vlan: builtins.attrNames (lib.filterAttrs (_: net: net.vlan or null == vlan) guest.site.net);
      macvtapInterfaces = builtins.filter (
        interface: interface.type == "macvtap"
      ) guest.microvm.interfaces;
      vlanNetworksOf = interface: vlanNetworks (hostVlans.${interface.macvtap.link} or null);
      misnamed = builtins.filter (
        interface:
        let
          networks = vlanNetworksOf interface;
        in
        builtins.length networks != 1 || namesFor (lib.toLower interface.mac) != networks
      ) macvtapInterfaces;
      ipv4AddressesFor =
        mac:
        builtins.filter (address: builtins.match "[0-9.]+/[0-9]+" address != null) (
          lib.concatLists (
            lib.mapAttrsToList (_: network: network.address or [ ]) (
              lib.filterAttrs (
                _: network: lib.toLower (network.matchConfig.MACAddress or "") == mac
              ) guest.systemd.network.networks
            )
          )
        );
      misaddressed = builtins.filter (
        interface:
        let
          networks = vlanNetworksOf interface;
          net = guest.site.net.${builtins.head networks};
        in
        builtins.length networks == 1
        &&
          ipv4AddressesFor (lib.toLower interface.mac)
          != map (address: "${address}/${toString net.subnet4Len}") (
            net.hosts4.${guest.networking.hostName} or [ ]
          )
      ) macvtapInterfaces;
      nftablesNames =
        lib.concatMap
          (
            match:
            builtins.filter (name: name != "") (
              lib.splitString "," (lib.replaceStrings [ " " "\"" "{" "}" ] [ "" "" "" "" ] (builtins.head match))
            )
          )
          (
            builtins.filter builtins.isList (
              builtins.split "[io]ifname (\\{[^}]*}|\"[^\"]*\"|[A-Za-z0-9_.-]+)" (
                lib.concatMapStringsSep "\n" (table: table.content) (
                  builtins.attrValues guest.networking.nftables.tables
                )
              )
            )
          );
      referencedNames =
        nftablesNames
        ++ builtins.attrNames guest.networking.firewall.interfaces
        ++ guest.networking.nat.internalInterfaces
        ++ lib.optional (
          guest.networking.nat.externalInterface != null
        ) guest.networking.nat.externalInterface;
      unassigned = builtins.filter (
        name: guest.site.net ? ${name} && !(builtins.elem name assignedNames)
      ) (lib.unique referencedNames);
    in
    lib.optional (
      !lib.all (name: name < "99-default") (builtins.attrNames renames)
    ) "${guestName}: a rename sorts after 99-default.link"
    ++ lib.optional (
      !lib.all (mac: builtins.elem mac interfaceMacs) renamedMacs
    ) "${guestName}: a link renames a MAC that is not a guest interface"
    ++ lib.optional (
      !lib.all (mac: builtins.elem mac renamedMacs) interfaceMacs
    ) "${guestName}: a guest interface MAC has no rename"
    ++ map (
      name: "${guestName}: ${name} is referenced but no link names a guest interface ${name}"
    ) unassigned
    ++ map (
      interface:
      "${guestName}: ${interface.id} on ${interface.macvtap.link} is not named after that VLAN's site network"
    ) misnamed
    ++ map (
      interface:
      "${guestName}: ${interface.id} on ${interface.macvtap.link} is not addressed with the guest's address on that VLAN's site network"
    ) misaddressed;
  interfaceFailures = lib.concatMap interfaceNameFailures placements;
  hostStoreGuestsWithGc = builtins.attrNames (
    lib.filterAttrs (
      _: configuration:
      let
        guest = configuration.config.modules.microvm-guest or { };
      in
      (guest.enable or false) && guest.sharesHostStore && configuration.config.systemd.timers ? nix-gc
    ) configurations
  );
  debordConfig = configurations.debord.config;
  wardConfig = configurations.ward.config;
  wardHostSecrets = debordConfig.modules.services.onepassword-systemd-credentials.microvmSecrets.ward;
  wardMountPoint = wardConfig.modules.microvm-guest.hostSecrets.mountPoint;
  wardStateDir = "${debordConfig.microvm.stateDir}/ward";
  wardBackingParent = "${wardStateDir}/var";
  wardBackingMount = "${wardBackingParent}/lib";
  debordMicrovmTmpfiles = debordConfig.systemd.tmpfiles.settings."10-microvm";
  wardBackingShares = builtins.filter (
    share: lib.hasPrefix "${wardStateDir}/" share.source
  ) wardConfig.microvm.shares;
  wardBackingParentRule = debordMicrovmTmpfiles.${wardBackingParent}.d or null;
  wardServices = [
    "ts-egress"
    "ts-broker"
    "cliproxy-api"
  ];
  wardLoadedSecrets =
    service:
    map (lib.removePrefix "${wardMountPoint}/") (
      builtins.filter (lib.hasPrefix "${wardMountPoint}/") (
        map (
          entry: lib.last (lib.splitString ":" entry)
        ) wardConfig.systemd.services.${service}.serviceConfig.LoadCredential
      )
    );
  opReferences =
    value:
    if builtins.isAttrs value then
      lib.concatMap opReferences (builtins.attrValues value)
    else if builtins.isList value then
      lib.concatMap opReferences value
    else
      lib.optional (builtins.isString value && lib.hasPrefix "op://" value) value;
  inMootWard = lib.all (lib.hasPrefix "op://mootward/");
  wardCliproxy = wardConfig.modules.services.cliproxy-api;
  wardCliproxyRefs = opReferences wardCliproxy.settings;
  wardSwampPlaced = wardConfig.modules.services.household-swamp.host == "ward";
  wardEgressStatic = wardConfig.modules.services.ts-egress.connector.enable;
  wardOwnerPinned =
    user: uid: group: gid:
    (wardConfig.users.users.${user}.uid or null) == uid
    && (wardConfig.users.users.${user}.group or null) == group
    && (wardConfig.users.groups.${group}.gid or null) == gid;
  wardOwnerAbsent = name: !(wardConfig.users.users ? ${name}) && !(wardConfig.users.groups ? ${name});
  wardSocketOnlyGroups = [
    "household-swamp-memory"
    "ts-broker-connector"
    "ts-broker-authorize"
    "ts-egress-connector"
  ];
in
assert lib.assertMsg (lib.all placementUsesSecretAwareOutput placements)
  "Every public guest placement must target the guest-declared host and use its secret-aware output";
assert lib.assertMsg (lib.all placementHasMacvtapParents placements)
  "Every guest MACVTAP parent must be generated on its host";
assert lib.assertMsg (lib.all placementHasMootNode placements)
  "Every Moot VM guest must have a tailnet node record on its host";
assert lib.assertMsg (viewerWiringFailures == [ ])
  "Host mootViewers and guest browserViewer gates must agree: ${lib.concatStringsSep "; " viewerWiringFailures}";
assert lib.assertMsg (interfaceFailures == [ ])
  "Every guest interface must be renamed by a link that matches its MAC before 99-default.link, to the site network of its host VLAN parent, and addressed on that network, which its firewall and NAT use: ${lib.concatStringsSep "; " interfaceFailures}";
assert lib.assertMsg (hostStoreGuestsWithGc == [ ])
  "A guest on the host's read-only /nix/store must not run nix-gc: ${lib.concatStringsSep ", " hostStoreGuestsWithGc}";
assert lib.assertMsg (
  lib.sort lib.lessThan (lib.unique (lib.concatMap wardLoadedSecrets wardServices))
  == lib.sort lib.lessThan (builtins.attrNames wardHostSecrets)
) "debord must materialize exactly the host-secrets files ward services load";
assert lib.assertMsg (inMootWard (
  builtins.attrValues wardHostSecrets
)) "ward host secrets must come only from the mootward vault";
assert lib.assertMsg (
  wardCliproxyRefs != [ ] && inMootWard wardCliproxyRefs
) "CLIProxyAPI runtime references on ward must come only from mootward";
assert lib.assertMsg (lib.all
  (reference: wardHostSecrets.${baseNameOf wardCliproxy.credentials.${reference}} == reference)
  wardCliproxyRefs
) "Each CLIProxyAPI reference must read the host-secret debord materializes for it";
assert lib.assertMsg (
  wardBackingShares != [ ] && lib.all (share: share.source == wardBackingMount) wardBackingShares
) "Every ward state-backed virtiofs share must sit under ${wardBackingMount}";
assert lib.assertMsg (
  wardBackingParentRule != null
  && wardBackingParentRule.user == "root"
  && wardBackingParentRule.group == "root"
  && wardBackingParentRule.mode == "0700"
) "debord must restrict ${wardBackingParent} to root:root 0700 via 10-microvm tmpfiles";
assert lib.assertMsg (
  (debordMicrovmTmpfiles.${wardBackingMount} or { }) == { }
) "debord must suppress the nested ${wardBackingMount} tmpfiles rule";
assert lib.assertMsg (
  wardOwnerPinned "cliproxyapi" 999 "cliproxyapi" 999
  && wardConfig.systemd.services.cliproxy-api.serviceConfig.User == "cliproxyapi"
  && wardConfig.systemd.services.cliproxy-api.serviceConfig.Group == "cliproxyapi"
  && wardOwnerPinned "ts-broker" 995 "ts-broker" 993
  && (wardConfig.users.groups.ts-broker-clients.gid or null) == 992
  && wardConfig.systemd.services.ts-broker.serviceConfig.User == "ts-broker"
  && wardConfig.systemd.services.ts-broker.serviceConfig.Group == "ts-broker-clients"
) "ward must preserve baseline persistent state owners without chown";
assert lib.assertMsg (
  if wardSwampPlaced then
    wardOwnerPinned "household-swamp" 953 "household-swamp" 953
    && wardOwnerPinned "household-swamp-sync" 954 "household-swamp-sync" 954
    && wardOwnerPinned "moot-swamp" 956 "moot-swamp" 956
  else
    lib.all wardOwnerAbsent [
      "household-swamp"
      "household-swamp-sync"
      "moot-swamp"
    ]
) "ward must pin Swamp persistent owners only when household-swamp is placed on ward";
assert lib.assertMsg (
  if wardEgressStatic then
    wardOwnerPinned "ts-egress" 957 "ts-egress" 957
    && !(wardConfig.systemd.services.ts-egress.serviceConfig.DynamicUser or false)
  else
    wardOwnerAbsent "ts-egress"
    && (wardConfig.systemd.services.ts-egress.serviceConfig.DynamicUser or false)
) "ward must pin ts-egress only under static connector opt-in and never predeclare DynamicUser";
assert lib.assertMsg (
  lib.all wardOwnerAbsent [
    "household-swamp-install"
    "moot-swamp-proxy"
  ]
  && lib.all (
    g: !(wardConfig.users.groups ? ${g}) || wardConfig.users.groups.${g}.gid == null
  ) wardSocketOnlyGroups
) "ward must not predeclare DynamicUser owners or pin socket-only groups";
pkgs.runCommand "check-guest-host-wiring" { } "touch $out"

{
  config,
  lib,
  options,
  pkgs,
  ...
}:
let
  cfg = config.modules.microvm-host;
  nodes = cfg.mootNodes;
  activeVms = lib.filterAttrs (_: members: members != { }) cfg.mootViewers;

  etcFile = name: suffix: "moot-viewers/${name}.${suffix}";
  viewerInstance = vm: id: "${vm}-${id}";
  viewerUser = vm: id: "moot-viewer-${viewerInstance vm id}";
  duplicates = list: lib.filter (x: lib.count (y: y == x) list > 1) (lib.unique list);

  hasOnePasswordCreds =
    options ? modules
    && options.modules ? services
    && options.modules.services ? onepassword-systemd-credentials;
  hasImpermanence = options ? environment && options.environment ? persistence;
  onePasswordEnabled =
    hasOnePasswordCreds && (config.modules.services.onepassword-systemd-credentials.enable or false);
  onePasswordSocket =
    if hasOnePasswordCreds then
      config.modules.services.onepassword-systemd-credentials.socketPath
    else
      "/run/onepassword-credential-provider.sock";

  viewers = lib.concatMapAttrs (
    vm: members:
    let
      node = nodes.${vm} or null;
    in
    lib.mapAttrs' (
      id: viewer:
      let
        instance = viewerInstance vm id;
      in
      lib.nameValuePair instance {
        inherit
          vm
          id
          instance
          node
          ;
        inherit (viewer)
          hostname
          port
          authKey
          advertiseTags
          ;
        member = if node != null then node.members.${id} or null else null;
        user = viewerUser vm id;
        isOpRef = viewer.authKey != null && lib.hasPrefix "op://" viewer.authKey;
      }
    ) members
  ) activeVms;

  viewersOf = vm: lib.filter (v: v.vm == vm) (builtins.attrValues viewers);
  opViewers = lib.filterAttrs (_: v: v.isOpRef) viewers;

  allNodeHostnames = lib.concatLists (
    lib.mapAttrsToList (
      _: node: [ node.hostname ] ++ lib.mapAttrsToList (_: m: m.hostname) node.members
    ) nodes
  );
  allViewerHostnames = map (v: v.hostname) (builtins.attrValues viewers);
  duplicateHostnames = duplicates allViewerHostnames;
  duplicateAuthKeys = duplicates (
    lib.filter (k: k != null) (map (v: v.authKey) (builtins.attrValues viewers))
  );

  nonViewerGuestPorts =
    node:
    lib.unique (
      [ node.t3Port ]
      ++ lib.optional (node.builder != null) node.builder.daemonPort
      ++ lib.concatLists (
        lib.mapAttrsToList (_: m: [
          m.t3Port
          m.ingressPort
        ]) node.members
      )
    );

  nonViewerPortSet = node: lib.concatMapStringsSep "," toString (nonViewerGuestPorts node);

  nodePortSet =
    node:
    [
      node.proxyPort
      node.t3Port
    ]
    ++ lib.concatLists (
      lib.mapAttrsToList (_: m: [
        m.proxyPort
        m.t3Port
        m.ingressPort
      ]) node.members
    );

  guestMemberOf =
    vm: id:
    let
      guest = cfg.guests.${vm} or null;
      members = if guest != null then guest.modules.microvm-guest.mootWright.members or [ ] else [ ];
    in
    lib.findFirst (m: (m.id or null) == id) null members;

  guestViewerIds =
    vm:
    let
      guest = cfg.guests.${vm} or null;
      wrightMembers =
        if guest != null then guest.modules.microvm-guest.mootWright.members or [ ] else [ ];
      gate = if guest != null then guest.modules.microvm-guest.mootViewerGate or null else null;
      gateMembers =
        if gate != null && (gate.enable or false) then
          lib.attrNames (lib.filterAttrs (_: m: m.enable or false) (gate.members or { }))
        else
          [ ];
      wrightViewerIds = map (m: m.id) (lib.filter (m: m.browserViewer or false) wrightMembers);
    in
    lib.unique (wrightViewerIds ++ gateMembers);

  nodeOpAuthKeys = lib.optionals hasOnePasswordCreds (
    lib.concatLists (
      lib.mapAttrsToList (
        unit: creds: lib.optionals (lib.hasPrefix "moot-node@" unit) (builtins.attrValues creds)
      ) config.modules.services.onepassword-systemd-credentials.consumers
    )
  );

  viewerFailures =
    _: v:
    let
      scope = "modules.microvm-host.mootViewers.${v.vm}.${v.id}";
      guest = cfg.guests.${v.vm} or null;
      guestWright = if guest != null then guest.modules.microvm-guest.mootWright or { } else { };
      guestGate = if guest != null then guest.modules.microvm-guest.mootViewerGate or null else null;
      guestGateMember = if guestGate != null then guestGate.members.${v.id} or null else null;
      guestIngressPorts =
        if guest != null then guest.modules.microvm-guest.mootVm.network.ingressPorts or [ ] else [ ];
      guestTailnet = if guestGate != null then guestGate.tailnet or "" else "";
      guestMember = guestMemberOf v.vm v.id;
      badTags = lib.filter (tag: builtins.match "tag:[a-z0-9-]+-browser" tag == null) v.advertiseTags;
      nodeAuthKeys =
        if v.node == null then
          [ ]
        else
          [ v.node.authKeyFile ] ++ lib.mapAttrsToList (_: m: m.authKeyFile) v.node.members;
    in
    lib.optional (
      v.node == null
    ) "${scope} names VM ${v.vm}, which has no modules.microvm-host.mootNodes record."
    ++ lib.optional (
      v.node != null && v.node.builder != null
    ) "${scope} cannot attach a browser viewer to builder node ${v.vm}."
    ++ lib.optional (
      builtins.match "[a-z][a-z0-9-]*" v.id == null
    ) "${scope} needs a member id of lowercase letters, digits and dashes."
    ++ lib.optional (
      v.node != null && v.node.builder == null && v.member == null
    ) "${scope} names a member not configured in modules.microvm-host.mootNodes.${v.vm}.members."
    ++ lib.optional (
      builtins.stringLength v.user > 31
    ) "${scope} produces system user name ${v.user} longer than 31 characters."
    ++ lib.optional (
      !(lib.hasSuffix "-browser" v.hostname)
    ) "${scope}.hostname (${v.hostname}) must end with -browser."
    ++
      lib.optional (v.member != null && v.hostname != "${v.member.hostname}-browser")
        "${scope}.hostname must be ${v.member.hostname}-browser to match the member's viewer origin contract."
    ++ lib.optional (builtins.elem v.hostname allNodeHostnames) "${scope}.hostname (${v.hostname}) collides with a Moot node or member node hostname."
    ++ lib.optional (
      v.node != null && builtins.elem v.port (nodePortSet v.node)
    ) "${scope}.port (${toString v.port}) clashes with an existing Moot port on ${v.vm}."
    ++ lib.optional (
      guest != null && !(guestWright.enable or false)
    ) "${scope} names a MicroVM that is not a Moot wright."
    ++ lib.optional (
      guest != null && (guestWright.enable or false) && guestMember == null
    ) "${scope} names a member not configured in guest modules.microvm-guest.mootWright.members."
    ++
      lib.optional (guestMember != null && !(guestMember.browserViewer or false))
        "${scope} enables a host browser viewer, but guest member ${v.id} does not have browserViewer enabled."
    ++
      lib.optional
        (
          guestMember != null && (guestMember.viewerPort or null) != null && guestMember.viewerPort != v.port
        )
        "${scope}.port (${toString v.port}) disagrees with guest viewerPort (${toString guestMember.viewerPort})."
    ++ lib.optional (
      guestMember != null
      && (guestMember.splitterPort or null) != null
      && guestMember.splitterPort == v.port
    ) "${scope}.port (${toString v.port}) clashes with guest splitterPort."
    ++ lib.optional (
      guest != null
      && (guestWright.enable or false)
      && guestGate != null
      && (!(guestGate.enable or false) || guestGateMember == null || !(guestGateMember.enable or false))
    ) "${scope} requires guest modules.microvm-guest.mootViewerGate.members.${v.id}.enable."
    ++
      lib.optional
        (
          guestGateMember != null && (guestGateMember.enable or false) && guestGateMember.viewerPort != v.port
        )
        "${scope}.port (${toString v.port}) disagrees with guest mootViewerGate viewerPort (${toString guestGateMember.viewerPort})."
    ++
      lib.optional
        (
          guestGateMember != null
          && (guestGateMember.enable or false)
          && guestTailnet != ""
          && guestGateMember.viewerHost != "${v.hostname}.${guestTailnet}"
        )
        "${scope}.hostname (${v.hostname}) disagrees with guest mootViewerGate viewerHost (${guestGateMember.viewerHost})."
    ++
      lib.optional
        (
          guestGate != null
          && (guestGate.enable or false)
          && v.node != null
          && (
            guestGate.tapHostAddress != v.node.tap.hostAddress
            || guestGate.guestAddress != v.node.tap.guestAddress
          )
        )
        "${scope} disagrees with guest mootViewerGate tap addresses (${v.node.tap.hostAddress}/${v.node.tap.guestAddress} vs ${guestGate.tapHostAddress}/${guestGate.guestAddress})."
    ++ lib.optional (
      guestGateMember != null
      && (guestGateMember.enable or false)
      && guestIngressPorts != [ ]
      && !(builtins.elem v.port guestIngressPorts)
    ) "${scope}.port (${toString v.port}) is missing from guest mootVm.network.ingressPorts."
    ++ lib.optional (
      v.authKey == null
    ) "${scope}.authKey must be explicitly configured with a dedicated per-viewer bootstrap credential."
    ++ lib.optional (
      v.authKey != null && lib.hasPrefix builtins.storeDir v.authKey
    ) "${scope}.authKey must not come from the Nix store."
    ++
      lib.optional (v.authKey != null && v.authKey == onePasswordSocket)
        "${scope}.authKey must be an op:// reference rather than the credential provider socket path, so exact-unit authorization is wired automatically."
    ++ lib.optional (
      v.authKey != null && !v.isOpRef && builtins.elem v.authKey nodeAuthKeys
    ) "${scope}.authKey must be a dedicated viewer credential, not a moot-node@ authKeyFile."
    ++ lib.optional (
      v.authKey != null && v.isOpRef && builtins.elem v.authKey nodeOpAuthKeys
    ) "${scope}.authKey must be a dedicated viewer credential, not a moot-node@ 1Password reference."
    ++
      lib.optional (v.isOpRef && !onePasswordEnabled)
        "${scope}.authKey uses an op:// reference, which requires modules.services.onepassword-systemd-credentials.enable."
    ++
      lib.optional (badTags != [ ])
        "${scope}.advertiseTags may contain only viewer-only tags matching tag:*-browser (got: ${lib.concatStringsSep ", " badTags}).";

  missingHostViewerFailures = lib.concatLists (
    lib.mapAttrsToList (
      vm: _:
      let
        hostViewers = cfg.mootViewers.${vm} or { };
      in
      map (
        id:
        "Moot MicroVM ${vm} enables browser viewer for member ${id}, which has no modules.microvm-host.mootViewers.${vm}.${id} record."
      ) (lib.filter (id: !(hostViewers ? ${id})) (guestViewerIds vm))
    ) cfg.guests
  );

  vmFailures =
    vm: _:
    let
      vmPorts = map (v: v.port) (viewersOf vm);
      clashing = duplicates vmPorts;
    in
    lib.optional (clashing != [ ])
      "modules.microvm-host.mootViewers.${vm} shares viewer ports: ${
        lib.concatMapStringsSep ", " toString clashing
      }";

  failures =
    lib.optional (duplicateHostnames != [ ])
      "modules.microvm-host.mootViewers share hostnames: ${lib.concatStringsSep ", " duplicateHostnames}"
    ++
      lib.optional (duplicateAuthKeys != [ ])
        "modules.microvm-host.mootViewers must give each viewer its own dedicated authKey: ${lib.concatStringsSep ", " duplicateAuthKeys}"
    ++ lib.concatLists (lib.mapAttrsToList vmFailures activeVms)
    ++ lib.concatLists (lib.mapAttrsToList viewerFailures viewers)
    ++ missingHostViewerFailures;

  reconcileViewerFirewall = pkgs.writeShellScript "moot-viewer-firewall" ''
    set -euo pipefail

    ip="${lib.getExe' pkgs.iproute2 "ip"}"
    nft="${lib.getExe pkgs.nftables}"
    id_bin="${pkgs.coreutils}/bin/id"
    sha256_bin="${pkgs.coreutils}/bin/sha256sum"
    cut_bin="${pkgs.coreutils}/bin/cut"

    lockdown=0
    if [ "''${1:-}" = "--lockdown" ]; then
      lockdown=1
      shift
      if [ "$#" -ne 5 ]; then
        echo "moot-viewer-firewall: --lockdown requires <vm> <tap> <tap-host> <guest> <nonviewer-ports>" >&2
        exit 1
      fi
      vm="$1"
      MOOT_TAP="$2"
      MOOT_TAP_HOST="$3"
      MOOT_GUEST="$4"
      MOOT_NONVIEWER_GUEST_PORTS="$5"
      MOOT_VIEWER_RULES=""
    else
      if [ "$#" -ne 1 ]; then
        echo "moot-viewer-firewall: expected <vm>" >&2
        exit 1
      fi
      vm="$1"
    fi

    ns="moot-$vm"
    in_ns() { "$ip" netns exec "$ns" "$@"; }

    for var in MOOT_TAP MOOT_TAP_HOST MOOT_GUEST MOOT_NONVIEWER_GUEST_PORTS; do
      if [ -z "''${!var:-}" ]; then
        echo "moot-viewer-firewall: missing $var for $vm" >&2
        exit 1
      fi
    done

    declare -a input_allow_rules=()
    declare -a output_allow_rules=()
    declare -a uids=()
    declare -A seen_ports=()
    declare -A seen_uids=()
    declare -A seen_marks=()

    if [ "$lockdown" -eq 0 ]; then
      for entry in ''${MOOT_VIEWER_RULES:-}; do
        user="''${entry%%:*}"
        port="''${entry##*:}"
        if [ -z "$user" ] || [ -z "$port" ] || [ "$user" = "$entry" ] || ! [[ "$port" =~ ^[0-9]+$ ]]; then
          echo "moot-viewer-firewall: malformed rule '$entry' for $vm" >&2
          exit 1
        fi
        uid="$("$id_bin" -u "$user")"
        if [ -z "$uid" ] || [ "$uid" -eq 0 ]; then
          echo "moot-viewer-firewall: invalid uid '$uid' for $user" >&2
          exit 1
        fi
        hex="$(printf '%s:%s' "$uid" "$port" | "$sha256_bin" | "$cut_bin" -c1-7)"
        mark="0x8''${hex}"
        if [ -n "''${seen_ports[$port]:-}" ] || [ -n "''${seen_uids[$uid]:-}" ] || [ -n "''${seen_marks[$mark]:-}" ]; then
          echo "moot-viewer-firewall: duplicate viewer port/uid/mark for $entry on $vm" >&2
          exit 1
        fi
        seen_ports[$port]=1
        seen_uids[$uid]=1
        seen_marks[$mark]=1
        input_allow_rules+=("ct direction reply ct state established ct mark $mark tcp sport $port accept")
        output_allow_rules+=("meta skuid $uid ct state new oifname \"$MOOT_TAP\" ip saddr $MOOT_TAP_HOST ip daddr $MOOT_GUEST tcp dport $port ct mark set $mark accept")
        output_allow_rules+=("ct direction original ct state established ct mark $mark oifname \"$MOOT_TAP\" ip saddr $MOOT_TAP_HOST ip daddr $MOOT_GUEST tcp dport $port accept")
        uids+=("$uid")
      done

      if [ "''${#uids[@]}" -eq 0 ]; then
        echo "moot-viewer-firewall: no viewer rules configured for $vm" >&2
        exit 1
      fi
    fi

    {
      echo "table inet moot-viewer"
      echo "flush table inet moot-viewer"
      echo "table inet moot-viewer {"
      echo "  chain input {"
      echo "    type filter hook input priority filter; policy accept;"
      echo "    iifname != \"$MOOT_TAP\" accept"
      echo "    ip saddr != $MOOT_GUEST accept"
      echo "    ip daddr != $MOOT_TAP_HOST accept"
      echo "    ct direction original accept"
      echo "    ct direction reply tcp sport { $MOOT_NONVIEWER_GUEST_PORTS } accept"
      for rule in "''${input_allow_rules[@]}"; do
        echo "    $rule"
      done
      echo "    meta l4proto tcp counter reject with tcp reset"
      echo "    counter drop"
      echo "  }"
      echo "  chain output {"
      echo "    type filter hook output priority filter; policy accept;"
      if [ "''${#uids[@]}" -gt 0 ]; then
        uid_set="$(IFS=,; echo "''${uids[*]}")"
        echo "    meta skuid { $uid_set } ip daddr $MOOT_TAP_HOST meta l4proto tcp counter reject with tcp reset"
        echo "    meta skuid { $uid_set } ip daddr $MOOT_TAP_HOST counter drop"
        echo "    meta skuid { $uid_set } ip daddr 127.0.0.1 tcp dport 15001 counter reject with tcp reset"
        echo "    meta skuid { $uid_set } ip daddr 127.0.0.1 udp dport 15001 counter drop"
      fi
      echo "    ip daddr != $MOOT_GUEST accept"
      echo "    ct direction reply ct state established accept"
      for rule in "''${output_allow_rules[@]}"; do
        echo "    $rule"
      done
      if [ "''${#uids[@]}" -gt 0 ]; then
        echo "    meta skuid { $uid_set } ip daddr $MOOT_GUEST meta l4proto tcp counter reject with tcp reset"
        echo "    meta skuid { $uid_set } ip daddr $MOOT_GUEST counter drop"
      fi
      echo "    oifname \"$MOOT_TAP\" ip saddr $MOOT_TAP_HOST ip daddr $MOOT_GUEST tcp dport { $MOOT_NONVIEWER_GUEST_PORTS } accept"
      echo "    ip daddr $MOOT_GUEST meta l4proto tcp counter reject with tcp reset"
      echo "    ip daddr $MOOT_GUEST counter drop"
      echo "  }"
      echo "  chain forward {"
      echo "    type filter hook forward priority filter - 1; policy drop;"
      echo "    ip daddr $MOOT_GUEST counter drop"
      echo "  }"
      echo "}"
    } | in_ns "$nft" -f -
  '';

  lockdownCmd =
    vm: node:
    "${reconcileViewerFirewall} --lockdown ${
      lib.escapeShellArgs [
        vm
        node.tap.id
        node.tap.hostAddress
        node.tap.guestAddress
        (nonViewerPortSet node)
      ]
    }";

  startViewer = pkgs.writeShellScript "moot-viewer" ''
    set -euo pipefail
    TS_AUTHKEY="$(< "$CREDENTIALS_DIRECTORY/ts-authkey")"
    export TS_AUTHKEY
    exec ${lib.getExe pkgs.ts-plug} \
      -hostname "$MOOT_VIEWER_HOSTNAME" \
      -dir "$STATE_DIRECTORY" \
      -https-port "443:$MOOT_GUEST:$MOOT_VIEWER_PORT" \
      -response-header-timeout 0 \
      -localapi-socket "$STATE_DIRECTORY/localapi.sock" \
      ''${MOOT_VIEWER_ADVERTISE_TAGS:+-advertise-tags "$MOOT_VIEWER_ADVERTISE_TAGS"}
  '';
in
{
  options.modules.microvm-host.mootViewers = lib.mkOption {
    default = { };
    description = ''
      Opt-in browser viewer tailnet nodes for Moot member wrights, keyed by
      VM name then member id. Each viewer runs as moot-viewer@<vm>-<id> in
      the VM's existing network namespace with its own dedicated system user,
      persistent tsnet state directory, and viewer-only credential reference.
      The namespace firewall allows only that viewer's user to connect to its
      guest backend port, and blocks unrelated processes, sibling proxies,
      and forwarding. Disabled by default.
    '';
    type = lib.types.attrsOf (
      lib.types.attrsOf (
        lib.types.submodule (
          { name, ... }:
          {
            options = {
              hostname = lib.mkOption {
                type = lib.types.strMatching "[a-z][a-z0-9-]{0,62}";
                default = "wright-${name}-browser";
                defaultText = lib.literalExpression ''"wright-''${id}-browser"'';
                description = "Tailnet hostname of the viewer node; serves https://<hostname>.<tailnet>/.";
              };
              port = lib.mkOption {
                type = lib.types.port;
                description = "Guest backend TCP port for this member's browser viewer (3981 + slot).";
              };
              authKey = lib.mkOption {
                type = lib.types.nullOr (lib.types.strMatching "^(op://|/).+");
                default = null;
                description = ''
                  Dedicated viewer-only Tailscale auth key: a 1Password
                  op:// reference (automatically authorized only for the exact
                  moot-viewer@<vm>-<id> unit) or an absolute host file path
                  outside the Nix store (for offline fixtures). Required for
                  every enabled viewer; must be explicitly provisioned per viewer.
                '';
              };
              advertiseTags = lib.mkOption {
                type = lib.types.listOf (lib.types.strMatching "tag:[a-zA-Z0-9-]+");
                default = [ ];
                description = ''
                  Optional viewer-only ACL tags (tag:*-browser) requested by
                  an OAuth client secret; leave empty for a pre-tagged viewer
                  auth key. Member, stead, front, and egress tags are rejected.
                '';
              };
            };
          }
        )
      )
    );
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        assertions = map (message: {
          assertion = false;
          inherit message;
        }) failures;
      }
      (lib.mkIf (nodes != { }) {
        system.activationScripts.mootViewerFirewall = {
          deps = [
            "etc"
            "users"
          ];
          text = lib.concatStringsSep "\n" (
            lib.mapAttrsToList (
              vm: node:
              let
                isActive = activeVms ? ${vm};
                envFile = "/etc/${etcFile vm "firewall.env"}";
              in
              if isActive then
                ''
                  if [ -e "/run/netns/moot-${vm}" ]; then
                    (
                      set -a
                      # shellcheck disable=SC1090
                      source ${lib.escapeShellArg envFile}
                      set +a
                      ${reconcileViewerFirewall} ${lib.escapeShellArg vm}
                    )
                  fi
                ''
              else
                ''
                  if [ -e "/run/netns/moot-${vm}" ] && ${lib.getExe' pkgs.iproute2 "ip"} netns exec "moot-${vm}" ${lib.getExe pkgs.nftables} list table inet moot-viewer >/dev/null 2>&1; then
                    ${lockdownCmd vm node}
                  fi
                ''
            ) nodes
          );
        };
      })
      (lib.mkIf (viewers != { }) (
        lib.mkMerge [
          {
            users.users = lib.mapAttrs' (
              _: v:
              lib.nameValuePair v.user {
                isSystemUser = true;
                group = v.user;
              }
            ) viewers;
            users.groups = lib.mapAttrs' (_: v: lib.nameValuePair v.user { }) viewers;

            environment.etc =
              lib.concatMapAttrs (
                instance: v:
                lib.optionalAttrs (v.node != null) {
                  ${etcFile instance "env"}.text = ''
                    MOOT_TAP=${v.node.tap.id}
                    MOOT_TAP_HOST=${v.node.tap.hostAddress}
                    MOOT_GUEST=${v.node.tap.guestAddress}
                    MOOT_VIEWER_HOSTNAME=${v.hostname}
                    MOOT_VIEWER_PORT=${toString v.port}
                    MOOT_VIEWER_ADVERTISE_TAGS=${lib.concatStringsSep "," v.advertiseTags}
                  '';
                  ${etcFile instance "resolv.conf"}.text = ''
                    nameserver ${v.node.dnsResolver}
                  '';
                }
              ) viewers
              // lib.concatMapAttrs (
                vm: _:
                let
                  node = nodes.${vm} or null;
                  vmViewers = viewersOf vm;
                in
                lib.optionalAttrs (node != null) {
                  ${etcFile vm "firewall.env"}.text = ''
                    MOOT_TAP=${node.tap.id}
                    MOOT_TAP_HOST=${node.tap.hostAddress}
                    MOOT_GUEST=${node.tap.guestAddress}
                    MOOT_NONVIEWER_GUEST_PORTS=${nonViewerPortSet node}
                    MOOT_VIEWER_RULES="${lib.concatMapStringsSep " " (v: "${v.user}:${toString v.port}") vmViewers}"
                  '';
                }
              ) activeVms;

            systemd.services = {
              "moot-viewer-firewall@" = {
                description = "Viewer backend firewall for Moot VM %i";
                bindsTo = [ "moot-node-netns@%i.service" ];
                after = [ "moot-node-netns@%i.service" ];
                before = [
                  "microvm@%i.service"
                  "microvm-tap-interfaces@%i.service"
                ];
                partOf = [ "microvm@%i.service" ];
                serviceConfig = {
                  Type = "oneshot";
                  RemainAfterExit = true;
                  EnvironmentFile = "/etc/${etcFile "%i" "firewall.env"}";
                  ExecStart = "${reconcileViewerFirewall} %i";
                  ExecReload = "${reconcileViewerFirewall} %i";
                };
              };
              "moot-viewer@" = {
                description = "Browser viewer tailnet node %i of a Moot MicroVM";
                environment.TS_NO_LOGS_NO_SUPPORT = "true";
                serviceConfig = {
                  EnvironmentFile = "/etc/${etcFile "%i" "env"}";
                  BindReadOnlyPaths = [ "/etc/${etcFile "%i" "resolv.conf"}:/etc/resolv.conf" ];
                  User = "moot-viewer-%i";
                  Group = "moot-viewer-%i";
                  StateDirectory = "moot-viewers/%i";
                  StateDirectoryMode = "0700";
                  UMask = "0077";
                  ExecStart = startViewer;
                  CapabilityBoundingSet = "";
                  AmbientCapabilities = "";
                  NoNewPrivileges = true;
                  ProtectSystem = "strict";
                  ProtectHome = true;
                  PrivateTmp = true;
                  PrivateDevices = true;
                  ProtectKernelTunables = true;
                  ProtectKernelModules = true;
                  ProtectKernelLogs = true;
                  ProtectControlGroups = true;
                  ProtectClock = true;
                  ProtectHostname = true;
                  LockPersonality = true;
                  RestrictRealtime = true;
                  RestrictSUIDSGID = true;
                  RestrictNamespaces = true;
                  RestrictAddressFamilies = [
                    "AF_INET"
                    "AF_INET6"
                    "AF_UNIX"
                    "AF_NETLINK"
                  ];
                  Restart = "on-failure";
                  RestartSec = 5;
                };
              };
            }
            // lib.concatMapAttrs (
              vm: _:
              let
                node = nodes.${vm} or null;
                vmViewers = viewersOf vm;
              in
              {
                "microvm@${vm}" = {
                  overrideStrategy = "asDropin";
                  path = lib.mkForce [ ];
                  requires = [ "moot-viewer-firewall@${vm}.service" ];
                  wants = map (v: "moot-viewer@${v.instance}.service") vmViewers;
                  after = [ "moot-viewer-firewall@${vm}.service" ];
                };
                "microvm-tap-interfaces@${vm}" = {
                  overrideStrategy = "asDropin";
                  path = lib.mkForce [ ];
                  requires = [ "moot-viewer-firewall@${vm}.service" ];
                  after = [ "moot-viewer-firewall@${vm}.service" ];
                };
                "moot-viewer-firewall@${vm}" = {
                  overrideStrategy = "asDropin";
                  path = lib.mkForce [ ];
                  unitConfig.X-StopOnRemoval = false;
                  reloadTriggers = lib.optional (
                    node != null
                  ) config.environment.etc.${etcFile vm "firewall.env"}.source;
                };
              }
              // lib.optionalAttrs (node != null) {
                "moot-node-netns@${vm}" = {
                  overrideStrategy = "asDropin";
                  path = lib.mkForce [ ];
                  unitConfig.X-StopOnRemoval = false;
                  wants = [ "moot-viewer-firewall@${vm}.service" ];
                  serviceConfig.ExecStartPost = [ (lockdownCmd vm node) ];
                };
              }
            ) activeVms
            // lib.concatMapAttrs (instance: v: {
              "moot-viewer@${instance}" = {
                overrideStrategy = "asDropin";
                path = lib.mkForce [ ];
                bindsTo = [ "moot-node-netns@${v.vm}.service" ];
                requires = [ "moot-viewer-firewall@${v.vm}.service" ];
                after = [
                  "moot-node-netns@${v.vm}.service"
                  "moot-viewer-firewall@${v.vm}.service"
                ];
                partOf = [ "microvm@${v.vm}.service" ];
                restartTriggers = lib.optionals (v.node != null) [
                  config.environment.etc.${etcFile instance "env"}.source
                  config.environment.etc.${etcFile instance "resolv.conf"}.source
                ];
                serviceConfig = {
                  NetworkNamespacePath = "/run/netns/moot-${v.vm}";
                }
                // lib.optionalAttrs (v.authKey != null && !v.isOpRef) {
                  LoadCredential = [ "ts-authkey:${v.authKey}" ];
                  ExecStartPre = [ "${pkgs.coreutils}/bin/test -s %d/ts-authkey" ];
                };
              };
            }) viewers;
          }
          (lib.optionalAttrs hasImpermanence {
            environment.persistence."/persist".directories = [ "/var/lib/moot-viewers" ];
            systemd.units."var-lib-moot\\x2dviewers.mount.d/no-stop-on-removal.conf".text = ''
              [Unit]
              X-StopOnRemoval=false
            '';
          })
          (lib.optionalAttrs hasOnePasswordCreds (
            lib.mkIf (opViewers != { }) {
              modules.services.onepassword-systemd-credentials.consumers = lib.mapAttrs' (
                instance: v: lib.nameValuePair "moot-viewer@${instance}" { ts-authkey = v.authKey; }
              ) opViewers;
            }
          ))
        ]
      ))
    ]
  );
}

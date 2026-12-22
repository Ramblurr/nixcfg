{
  lib,
}:
let
  ipv4 = import ./ipv4.nix { inherit lib; };

  viewerPortForSlot = slot: 3981 + slot;

  viewerPortForSplitter = splitterPort: splitterPort + 100;

  unitNameFor = id: "viewer-gate-${id}";

  viewerHostFor = { name, tailnet }: "${name}-browser.${tailnet}";

  viewerOriginFor = args: "https://${viewerHostFor args}";

  viewerUrlFor = args: "${viewerOriginFor args}/";

  runtimeDirFor = uid: "/run/user/${toString uid}/mycroft-browser";

  socketPathFor = uid: "${runtimeDirFor uid}/selkies.sock";

  isCanonicalHost =
    host:
    builtins.isString host
    && builtins.match "[a-z0-9]([a-z0-9-]*[a-z0-9])?(\\.[a-z0-9]([a-z0-9-]*[a-z0-9])?)+" host != null
    && builtins.match "[0-9]+(\\.[0-9]+)+" host == null;

  isValidLogin =
    login: builtins.isString login && login != "" && builtins.match "[A-Za-z0-9._+@:-]+" login != null;

  isOwnerSocketPath =
    uid: path:
    let
      prefix = "/run/user/${toString uid}/";
    in
    builtins.isString path
    && lib.hasPrefix prefix path
    && path != prefix
    && builtins.match "/run/user/[0-9]+/[A-Za-z0-9._/-]+" path != null
    && !lib.hasInfix ".." path
    && !lib.hasInfix "//" path;

  isIpv4Address = address: ipv4.type.check address;

  validateMember =
    {
      tapHostAddress,
      guestAddress,
      member,
    }:
    let
      scope = "mootViewerGate.${member.id}";
    in
    lib.optional (
      !(builtins.isString member.id && builtins.match "[a-z][a-z0-9-]*" member.id != null)
    ) "${scope}: id must match [a-z][a-z0-9-]*."
    ++ lib.optional (
      !(builtins.isString member.name && builtins.match "[a-z][a-z0-9-]{0,31}" member.name != null)
    ) "${scope}: name must match [a-z][a-z0-9-]{0,31}."
    ++ lib.optional (
      !(builtins.isInt member.uid && member.uid >= 1000 && member.uid <= 59999)
    ) "${scope}: uid must be an integer between 1000 and 59999."
    ++ lib.optional (
      !(builtins.isInt member.viewerPort && member.viewerPort >= 1 && member.viewerPort <= 65535)
    ) "${scope}: viewerPort must be a valid TCP port."
    ++ lib.optional (!isIpv4Address tapHostAddress) "${scope}: tapHostAddress must be an IPv4 address."
    ++ lib.optional (!isIpv4Address guestAddress) "${scope}: guestAddress must be an IPv4 address."
    ++ lib.optional (
      tapHostAddress == guestAddress
    ) "${scope}: tapHostAddress and guestAddress must differ."
    ++ lib.optional (
      !isValidLogin member.ownerLogin
    ) "${scope}: ownerLogin must be a non-empty untagged Tailscale login without whitespace or quotes."
    ++ lib.optional (
      !isCanonicalHost member.viewerHost
    ) "${scope}: viewerHost must be a canonical lowercase DNS hostname without scheme, port, or path."
    ++
      lib.optional (!isOwnerSocketPath member.uid member.socketPath)
        "${scope}: socketPath must live directly under /run/user/${toString member.uid}/ without traversal.";

  assertValidMember =
    args:
    let
      errors = validateMember args;
    in
    if errors == [ ] then args else throw (lib.concatStringsSep "\n" errors);

  mkCaddyfileText =
    {
      tapHostAddress,
      guestAddress ? "10.77.0.2",
      member,
      bindDirective ? "bind fd/3",
    }:
    let
      checked = assertValidMember {
        inherit tapHostAddress guestAddress member;
      };
      m = checked.member;
      viewerOrigin = "https://${m.viewerHost}";
    in
    ''
      {
        admin off
        persist_config off
        auto_https off
      }

      (viewer_upstream) {
        reverse_proxy unix/${m.socketPath} {
          header_up -Cookie
          header_up -Authorization
          header_up -Selkies-Authorization
          header_up -Proxy-Authorization
          header_up -Tailscale-User-Login
          header_up -Tailscale-User-Name
          header_up -Tailscale-User-Profile-Pic
          header_up -Tailscale-Node-Name
          header_up -Tailscale-Node-Tags
          header_up -Tailscale-Node-User
          header_up -X-Forwarded-For
          header_up -X-Forwarded-Proto
          header_up -X-Forwarded-Host
          header_up -Forwarded
          header_down -Set-Cookie
          header_down -WWW-Authenticate
          flush_interval -1
        }
      }

      http://:${toString m.viewerPort} {
        ${bindDirective}

        header {
          Content-Security-Policy "frame-ancestors 'none'"
          X-Frame-Options "DENY"
          Referrer-Policy "no-referrer"
          X-Content-Type-Options "nosniff"
          Cross-Origin-Resource-Policy "same-origin"
          Cross-Origin-Opener-Policy "same-origin"
          -Set-Cookie
          -WWW-Authenticate
        }

        @not_tap_host not remote_ip ${tapHostAddress}
        @not_owner not expression `{http.request.header.Tailscale-User-Login} == '${m.ownerLogin}' && {http.request.header.Tailscale-Node-Tags} == '''`
        @bad_host not expression `{http.request.hostport} == '${m.viewerHost}'`
        @bad_origin {
          header Origin *
          not expression `{http.request.header.Origin} == '${viewerOrigin}'`
        }
        @encoded expression `{http.request.uri}.matches('(?i)%2e|%2f|%5c|%00|\\.\\.|\\\\') || {http.request.uri.path}.contains('//')`
        @framing expression `{http.request.header.Sec-Fetch-Dest}.matches('(?i)(^|,)(iframe|frame|embed|object|fencedframe)(,|$)')`
        @bad_site expression `{http.request.header.Sec-Fetch-Site} != ''' && {http.request.header.Sec-Fetch-Site} != 'same-origin' && {http.request.header.Sec-Fetch-Site} != 'none'`

        handle @not_tap_host {
          respond 403
        }
        handle @not_owner {
          respond 403
        }
        handle @bad_host {
          respond 403
        }
        handle @bad_origin {
          respond 403
        }
        handle @encoded {
          respond 403
        }
        handle @framing {
          respond 403
        }
        handle @bad_site {
          respond 403
        }

        @ws_attempt expression `{http.request.header.Connection}.matches('(?i)(^|[,\\s])upgrade($|[,\\s])') || {http.request.header.Upgrade} != ''' || {http.request.header.Sec-WebSocket-Key} != ''' || {http.request.header.Sec-WebSocket-Version} != '''`
        @ws_allowed {
          method GET
          path /api/websockets
          expression `{http.request.header.Connection}.matches('(?i)(^|[,\\s])upgrade($|[,\\s])') && {http.request.header.Upgrade}.matches('(?i)^websocket$') && {http.request.header.Origin} == '${viewerOrigin}' && ({http.request.header.Sec-Fetch-Site} == ''' || {http.request.header.Sec-Fetch-Site} == 'same-origin')`
        }
        handle @ws_allowed {
          import viewer_upstream
        }
        handle @ws_attempt {
          respond 403
        }

        @static_allowed {
          method GET HEAD
          path / /index.html /selkies-core.js /manifest.json /favicon.ico /icon.png /icon-512.png /selkies.svg /unfocused.svg /assets/* /codecs/*
        }
        @api_allowed {
          method GET
          path /api/status /api/websockets
          expression `{http.request.header.Sec-Fetch-Site} == ''' || {http.request.header.Sec-Fetch-Site} == 'same-origin'`
        }
        handle @static_allowed {
          import viewer_upstream
        }
        handle @api_allowed {
          import viewer_upstream
        }

        handle {
          respond 403
        }
      }
    '';

  mkCaddyfile =
    {
      pkgs ? throw "lib/moot-viewer-gate.nix: mkCaddyfile requires pkgs",
      caddyPackage ? pkgs.caddy,
      tapHostAddress,
      guestAddress ? "10.77.0.2",
      member,
      bindDirective ? "bind fd/3",
    }:
    let
      unit = unitNameFor member.id;
      raw = pkgs.writeText "${unit}.caddyfile.raw" (mkCaddyfileText {
        inherit
          tapHostAddress
          guestAddress
          member
          bindDirective
          ;
      });
    in
    pkgs.runCommand "${unit}.caddyfile"
      {
        nativeBuildInputs = [ caddyPackage ];
      }
      ''
        cp ${raw} "$out"
        caddy validate --adapter caddyfile --config "$out"
      '';

  mkLoopbackFirewallRule =
    member:
    ''oifname "lo" tcp dport ${toString member.viewerPort} meta skuid != ${toString member.uid} counter reject'';

  mkLoopbackFirewallTable =
    members:
    lib.concatLines (
      [
        "chain output {"
        "  type filter hook output priority filter; policy accept;"
      ]
      ++ map (member: "  ${mkLoopbackFirewallRule member}") members
      ++ [ "}" ]
    );

  mkSystemdUnits =
    {
      pkgs,
      caddyPackage ? pkgs.caddy,
      tapHostAddress,
      guestAddress,
      member,
    }:
    let
      unit = unitNameFor member.id;
      configFile = mkCaddyfile {
        inherit
          pkgs
          caddyPackage
          tapHostAddress
          guestAddress
          member
          ;
      };
    in
    {
      services.${unit} = {
        description = "Authenticated browser viewer gate for ${member.name}";
        environment = {
          XDG_CONFIG_HOME = "/run/${unit}";
          XDG_DATA_HOME = "/run/${unit}";
        };
        serviceConfig = {
          User = member.name;
          Group = member.name;
          RuntimeDirectory = unit;
          RuntimeDirectoryMode = "0700";
          NoNewPrivileges = true;
          ExecStart = "${lib.getExe caddyPackage} run --adapter caddyfile --config ${configFile}";
          Restart = "on-failure";
          RestartSec = 5;
        };
      };
      sockets.${unit} = {
        description = "Hold ${member.name}'s browser viewer gate port";
        wantedBy = [ "sockets.target" ];
        socketConfig = {
          ListenStream = "${guestAddress}:${toString member.viewerPort}";
          FreeBind = true;
        };
      };
    };
in
{
  inherit
    viewerPortForSlot
    viewerPortForSplitter
    unitNameFor
    viewerHostFor
    viewerOriginFor
    viewerUrlFor
    runtimeDirFor
    socketPathFor
    isCanonicalHost
    isValidLogin
    isOwnerSocketPath
    isIpv4Address
    validateMember
    mkCaddyfileText
    mkCaddyfile
    mkLoopbackFirewallRule
    mkLoopbackFirewallTable
    mkSystemdUnits
    ;
}

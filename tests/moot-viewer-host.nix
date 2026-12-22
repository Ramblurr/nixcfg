{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  gateHelper = import ../lib/moot-viewer-gate.nix { inherit lib; };
  homesteadMembers = (import ../config/moot-members.nix).homestead;
  brokerMembers = (import ../config/moot-broker-members.nix).members;
  ownerLoginFor =
    id: lib.head (lib.attrNames (lib.filterAttrs (_: memberId: memberId == id) brokerMembers));
  caseyOwnerLogin = ownerLoginFor "casey";
  vikiOwnerLogin = ownerLoginFor "viki";
  caseyMember = lib.findFirst (m: m.id == "casey") (throw "missing casey") homesteadMembers;
  vikiMember = lib.findFirst (m: m.id == "viki") (throw "missing viki") homesteadMembers;

  tsPlugViewerTest = pkgs.ts-plug.overrideAttrs (_: {
    buildPhase = ''
      runHook preBuild
      go test -c ./cmd/ts-multi-plug -o ts-plug-viewer-test
      runHook postBuild
    '';
    doCheck = false;
    installPhase = ''
      runHook preInstall
      install -Dm755 ts-plug-viewer-test "$out/bin/ts-plug-viewer-test"
      runHook postInstall
    '';
    postInstall = "";
  });

  realGuestGateCaddyfile = gateHelper.mkCaddyfile {
    inherit pkgs;
    tapHostAddress = "10.77.0.1";
    guestAddress = "10.77.0.2";
    bindDirective = "bind 10.77.0.2";
    member = {
      inherit (caseyMember) id;
      inherit (caseyMember) name;
      inherit (caseyMember) uid;
      inherit (caseyMember) viewerPort;
      ownerLogin = caseyOwnerLogin;
      viewerHost = gateHelper.viewerHostFor {
        inherit (caseyMember) name;
        tailnet = "example.ts.net";
      };
      socketPath = gateHelper.socketPathFor caseyMember.uid;
    };
  };

  realGuestGateEcho =
    pkgs.writers.writePython3Bin "real-gate-unix-echo" { flakeIgnore = [ "E501" ]; }
      ''
        import base64
        import hashlib
        import json
        import os
        import socket
        import struct
        import sys
        import threading

        sock_path = sys.argv[1]
        GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"


        def parse_http(conn):
            buf = b""
            while b"\r\n\r\n" not in buf:
                chunk = conn.recv(4096)
                if not chunk:
                    return None
                buf += chunk
            head, rest = buf.split(b"\r\n\r\n", 1)
            lines = head.decode("iso-8859-1").split("\r\n")
            method, target, _ = lines[0].split(" ", 2)
            headers = {}
            for line in lines[1:]:
                if ":" in line:
                    k, v = line.split(":", 1)
                    headers.setdefault(k.strip().lower(), []).append(v.strip())
            return method, target, headers, rest


        def read_exact(conn, buf, n):
            while len(buf) < n:
                chunk = conn.recv(n - len(buf))
                if not chunk:
                    raise EOFError("unexpected EOF")
                buf += chunk
            return buf[:n], buf[n:]


        def recv_ws_frame(conn, buf):
            hdr, buf = read_exact(conn, buf, 2)
            opcode = hdr[0] & 0x0F
            masked = bool(hdr[1] & 0x80)
            length = hdr[1] & 0x7F
            if length == 126:
                ext, buf = read_exact(conn, buf, 2)
                length = struct.unpack("!H", ext)[0]
            elif length == 127:
                ext, buf = read_exact(conn, buf, 8)
                length = struct.unpack("!Q", ext)[0]
            mask = b""
            if masked:
                mask, buf = read_exact(conn, buf, 4)
            payload, buf = read_exact(conn, buf, length)
            if masked:
                payload = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
            return opcode, payload, buf


        def send_ws_text(conn, text):
            data = text.encode("utf-8")
            if len(data) < 126:
                header = bytes([0x81, len(data)])
            else:
                header = bytes([0x81, 126]) + struct.pack("!H", len(data))
            conn.sendall(header + data)


        def handle(conn):
            try:
                parsed = parse_http(conn)
                if not parsed:
                    return
                method, target, headers, rest = parsed
                upgrade = any("websocket" in v.lower() for v in headers.get("upgrade", []))
                if upgrade and "sec-websocket-key" in headers:
                    key = headers["sec-websocket-key"][0]
                    accept = base64.b64encode(hashlib.sha1((key + GUID).encode()).digest()).decode()
                    resp = (
                        "HTTP/1.1 101 Switching Protocols\r\n"
                        "Upgrade: websocket\r\n"
                        "Connection: Upgrade\r\n"
                        f"Sec-WebSocket-Accept: {accept}\r\n"
                        "Set-Cookie: upstream-ws-leak=1; Path=/\r\n"
                        "WWW-Authenticate: Basic realm=\"bad\"\r\n"
                        "\r\n"
                    )
                    conn.sendall(resp.encode("iso-8859-1"))
                    send_ws_text(conn, json.dumps({"path": target, "headers": headers}))
                    opcode, payload, _ = recv_ws_frame(conn, rest)
                    if opcode == 1:
                        send_ws_text(conn, "echo:" + payload.decode("utf-8"))
                    return

                body = json.dumps({"method": method, "path": target, "headers": headers}).encode("utf-8")
                resp = (
                    "HTTP/1.1 200 OK\r\n"
                    "Content-Type: application/json\r\n"
                    f"Content-Length: {len(body)}\r\n"
                    "Set-Cookie: upstream-http-leak=1; Path=/\r\n"
                    "WWW-Authenticate: Basic realm=\"bad\"\r\n"
                    "Connection: close\r\n"
                    "\r\n"
                ).encode("iso-8859-1")
                conn.sendall(resp if method == "HEAD" else resp + body)
            finally:
                conn.close()


        os.makedirs(os.path.dirname(sock_path), mode=0o700, exist_ok=True)
        if os.path.exists(sock_path):
            os.unlink(sock_path)
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(sock_path)
        os.chmod(sock_path, 0o600)
        srv.listen(32)
        while True:
            c, _ = srv.accept()
            threading.Thread(target=handle, args=(c,), daemon=True).start()
      '';

  nonTapProbe = pkgs.writers.writePython3Bin "non-tap-gate-probe" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import sys

    ip, port, host, owner = sys.argv[1], int(sys.argv[2]), sys.argv[3], sys.argv[4]
    s = socket.create_connection((ip, port), timeout=3.0)
    req = (
        "GET / HTTP/1.1\r\n"
        f"Host: {host}\r\n"
        f"Tailscale-User-Login: {owner}\r\n"
        "Tailscale-Node-Tags: \r\n"
        "X-Forwarded-For: 10.77.0.1\r\n"
        "Sec-Fetch-Site: none\r\n"
        "Connection: close\r\n\r\n"
    ).encode("iso-8859-1")
    s.sendall(req)
    raw = b""
    while True:
        chunk = s.recv(4096)
        if not chunk:
            break
        raw += chunk
    s.close()
    status = int(raw.split(b"\r\n", 1)[0].decode("iso-8859-1").split(" ", 2)[1])
    print(status)
  '';

  homesteadNode = {
    tap = {
      id = "mw-homestead";
      hostAddress = "10.77.0.1";
      guestAddress = "10.77.0.2";
    };
    uplink = {
      id = "mn-homestead";
      hostAddress = "172.31.255.1";
      nodeAddress = "172.31.255.2";
    };
    authKeyFile = "/run/keys/homestead-ts-authkey";
    dnsResolver = "198.51.100.53";
    members = {
      casey = {
        hostname = "wright-casey";
        authKeyFile = "/run/keys/homestead-casey-ts-authkey";
        proxyPort = 1057;
        t3Port = 3781;
        ingressPort = 3881;
      };
      viki = {
        hostname = "wright-viki";
        authKeyFile = "/run/keys/homestead-viki-ts-authkey";
        proxyPort = 1058;
        t3Port = 3782;
        ingressPort = 3882;
      };
    };
  };

  worksteadNode = {
    tap = {
      id = "mw-workstead";
      hostAddress = "10.77.0.1";
      guestAddress = "10.77.0.2";
    };
    uplink = {
      id = "mn-workstead";
      hostAddress = "172.31.255.5";
      nodeAddress = "172.31.255.6";
    };
    authKeyFile = "/run/keys/workstead-ts-authkey";
    dnsResolver = "198.51.100.53";
  };

  anvilNode = {
    tap = {
      id = "mw-anvil";
      hostAddress = "10.77.0.1";
      guestAddress = "10.77.0.2";
    };
    uplink = {
      id = "mn-anvil";
      hostAddress = "172.31.255.9";
      nodeAddress = "172.31.255.10";
    };
    authKeyFile = "/run/keys/anvil-ts-authkey";
    dnsResolver = "198.51.100.53";
    builder = {
      allowTags = [ "tag:moot-workstead" ];
      hostKeyFile = "/run/keys/anvil-ssh-host-key";
    };
  };

  viewerConfig = {
    homestead = {
      casey = {
        port = 3981;
        authKey = "op://thingstead/thingstead-bootstrap/homestead-casey-browser-authkey";
      };
      viki = {
        port = 3982;
        authKey = "op://thingstead/thingstead-bootstrap/homestead-viki-browser-authkey";
      };
    };
  };

  evalHost =
    {
      nodes ? {
        homestead = homesteadNode;
        workstead = worksteadNode;
      },
      viewers ? { },
      onePasswordEnable ? true,
      guests ? { },
      extraModules ? [ ],
    }:
    (inputs.nixpkgs.lib.nixosSystem {
      inherit (pkgs.stdenv.hostPlatform) system;
      specialArgs = {
        inherit inputs;
        nodes = lib.mapAttrs (_: guestCfg: { config = guestCfg; }) guests;
      };
      modules = [
        { nixpkgs.pkgs = pkgs; }
        inputs.microvm.nixosModules.host
        inputs.impermanence.nixosModules.impermanence
        ../modules/motd.nix
        ../modules/microvm-host
        ../modules/services/onepassword-systemd-credentials.nix
        {
          networking.hostName = "thingstead-test";
          system.stateVersion = "26.05";
          fileSystems."/" = {
            device = "/dev/null";
            fsType = "ext4";
          };
          boot.loader.grub.enable = false;
          modules.services.onepassword-systemd-credentials = {
            enable = onePasswordEnable;
            connectHosts = [ "https://127.0.0.1:8443" ];
            bootstrapTokenFile = "/run/op-bootstrap-token";
          };
          modules.microvm-host = {
            enable = true;
            baseZfsDataset = "rpool/test";
            mootNodeUplinks = [ "eth1" ];
            mootNodes = nodes;
            mootViewers = viewers;
            selfDeployedGuests = builtins.attrNames guests;
          };
        }
      ]
      ++ extraModules;
    }).config;

  failuresOf =
    args:
    let
      c = evalHost args;
    in
    map (a: a.message) (lib.filter (a: !a.assertion) c.assertions);

  defaultHost = evalHost { };
  enabledHost = evalHost { viewers = viewerConfig; };
  taggedHost = evalHost {
    viewers.homestead.casey = viewerConfig.homestead.casey // {
      advertiseTags = [ "tag:wright-casey-browser" ];
    };
  };

  evalAssertions =
    assert failuresOf { } == [ ];
    assert !(defaultHost.systemd.services ? "moot-viewer@");
    assert !(defaultHost.systemd.services ? "moot-viewer-firewall@");
    assert !(defaultHost.users.users ? "moot-viewer-homestead-casey");
    assert !(defaultHost.environment.etc ? "moot-viewers/homestead-casey.env");
    assert !(defaultHost.environment.etc ? "moot-viewers/homestead.firewall.env");
    assert
      !(builtins.elem "moot-viewer-firewall@homestead.service" (
        defaultHost.systemd.services."microvm@homestead".requires or [ ]
      ));
    assert
      !(builtins.elem "moot-viewer-firewall@homestead.service" (
        defaultHost.systemd.services."microvm-tap-interfaces@homestead".requires or [ ]
      ));
    assert !(defaultHost.systemd.services ? "moot-node-netns@homestead");
    assert
      !(builtins.any (
        d: (d.directory or d) == "/var/lib/moot-viewers"
      ) defaultHost.environment.persistence."/persist".directories);
    assert defaultHost.modules.services.onepassword-systemd-credentials.consumers == { };

    assert failuresOf { viewers = viewerConfig; } == [ ];
    assert
      failuresOf {
        viewers.homestead.casey = viewerConfig.homestead.casey // {
          advertiseTags = [ "tag:wright-casey-browser" ];
        };
      } == [ ];
    assert enabledHost.systemd.services ? "moot-viewer@";
    assert enabledHost.systemd.services ? "moot-viewer-firewall@";
    assert builtins.elem "moot-viewer-firewall@homestead.service"
      enabledHost.systemd.services."microvm@homestead".requires;
    assert builtins.elem "moot-viewer-firewall@homestead.service"
      enabledHost.systemd.services."microvm@homestead".after;
    assert builtins.elem "moot-viewer-firewall@homestead.service"
      enabledHost.systemd.services."microvm-tap-interfaces@homestead".requires;
    assert builtins.elem "moot-viewer-firewall@homestead.service"
      enabledHost.systemd.services."microvm-tap-interfaces@homestead".after;
    assert builtins.elem "moot-viewer-firewall@homestead.service"
      enabledHost.systemd.services."moot-node-netns@homestead".wants;
    assert
      !(lib.hasInfix "Environment=\"PATH="
        enabledHost.systemd.units."moot-node-netns@homestead.service".text
      );
    assert enabledHost.systemd.services."moot-viewer-firewall@".serviceConfig ? ExecReload;
    assert enabledHost.systemd.services."moot-viewer-firewall@homestead".reloadTriggers != [ ];
    assert
      enabledHost.systemd.services."moot-viewer-firewall@homestead".unitConfig.X-StopOnRemoval == false;
    assert enabledHost.systemd.services."moot-viewer@homestead-casey".restartTriggers != [ ];
    assert enabledHost.systemd.services."moot-viewer@homestead-viki".restartTriggers != [ ];
    assert builtins.elem "moot-viewer@homestead-casey.service"
      enabledHost.systemd.services."microvm@homestead".wants;
    assert builtins.elem "moot-viewer@homestead-viki.service"
      enabledHost.systemd.services."microvm@homestead".wants;
    assert
      !(builtins.elem "moot-viewer-firewall@workstead.service" (
        enabledHost.systemd.services."microvm@workstead".requires or [ ]
      ));
    assert
      !(builtins.elem "moot-viewer-firewall@workstead.service" (
        enabledHost.systemd.services."microvm@workstead".wants or [ ]
      ));
    assert !(enabledHost.systemd.services ? "moot-node-netns@workstead");
    assert !(enabledHost.environment.etc ? "moot-viewers/workstead.firewall.env");
    assert
      enabledHost.systemd.services."moot-node@".serviceConfig.ExecStart
      == defaultHost.systemd.services."moot-node@".serviceConfig.ExecStart;
    assert
      enabledHost.systemd.services."moot-node-netns@".serviceConfig.ExecStart
      == defaultHost.systemd.services."moot-node-netns@".serviceConfig.ExecStart;
    assert
      enabledHost.modules.services.onepassword-systemd-credentials.consumers."moot-viewer@homestead-casey".ts-authkey
      == viewerConfig.homestead.casey.authKey;
    assert
      enabledHost.modules.services.onepassword-systemd-credentials.consumers."moot-viewer@homestead-viki".ts-authkey
      == viewerConfig.homestead.viki.authKey;
    assert builtins.any (
      d: (d.directory or d) == "/var/lib/moot-viewers"
    ) enabledHost.environment.persistence."/persist".directories;
    assert lib.hasInfix "nameserver 198.51.100.53"
      enabledHost.environment.etc."moot-viewers/homestead-casey.resolv.conf".text;
    assert lib.hasInfix "MOOT_VIEWER_ADVERTISE_TAGS=tag:wright-casey-browser"
      taggedHost.environment.etc."moot-viewers/homestead-casey.env".text;

    assert lib.any (lib.hasInfix "no modules.microvm-host.mootNodes record") (failuresOf {
      viewers.ghost.casey = {
        port = 3981;
        authKey = "/run/keys/ghost-casey-viewer";
      };
    });
    assert lib.any (lib.hasInfix "cannot attach a browser viewer to builder node") (failuresOf {
      nodes = {
        homestead = homesteadNode;
        anvil = anvilNode;
      };
      viewers.anvil.casey = {
        port = 3981;
        authKey = "/run/keys/anvil-casey-viewer";
      };
    });
    assert lib.any
      (lib.hasInfix "member not configured in modules.microvm-host.mootNodes.homestead.members")
      (failuresOf {
        viewers.homestead.stranger = {
          port = 3983;
          authKey = "/run/keys/stranger-viewer";
        };
      });

    assert lib.any (lib.hasInfix "shares viewer ports: 3981") (failuresOf {
      viewers.homestead = {
        casey = {
          port = 3981;
          authKey = "/run/keys/viewer-casey";
        };
        viki = {
          port = 3981;
          authKey = "/run/keys/viewer-viki";
        };
      };
    });
    assert lib.any (lib.hasInfix "clashes with an existing Moot port") (failuresOf {
      viewers.homestead.casey = {
        port = 3881;
        authKey = "/run/keys/viewer-casey";
      };
    });
    assert lib.any (lib.hasInfix "clashes with an existing Moot port") (failuresOf {
      viewers.homestead.casey = {
        port = 1057;
        authKey = "/run/keys/viewer-casey";
      };
    });
    assert lib.any (lib.hasInfix "disagrees with guest viewerPort") (failuresOf {
      viewers.homestead.casey = {
        port = 3981;
        authKey = "/run/keys/viewer-casey";
      };
      guests.homestead = {
        microvm = {
          interfaces = [ ];
          declaredRunner = {
            registerWithMachined = false;
            supportsNotifySocket = false;
          };
        };
        modules.microvm-guest = {
          mootVm = {
            enable = true;
            network = {
              tapId = "mw-homestead";
              hostAddress = "10.77.0.1";
              guestAddress = "10.77.0.2";
              prefixLength = 30;
              dnsResolver = "198.51.100.53";
              proxyPort = 1056;
            };
          };
          mootWright = {
            enable = true;
            t3Port = 3780;
            members = [
              {
                id = "casey";
                proxyPort = 1057;
                t3Port = 3781;
                splitterPort = 3881;
                phone = true;
                viewerPort = 3999;
              }
              {
                id = "viki";
                proxyPort = 1058;
                t3Port = 3782;
                splitterPort = 3882;
                phone = true;
              }
            ];
          };
        };
      };
    });

    assert lib.any (lib.hasInfix "must end with -browser") (failuresOf {
      viewers.homestead.casey = {
        hostname = "wright-casey";
        port = 3981;
        authKey = "/run/keys/viewer-casey";
      };
    });
    assert lib.any (lib.hasInfix "must be wright-casey-browser") (failuresOf {
      viewers.homestead.casey = {
        hostname = "other-browser";
        port = 3981;
        authKey = "/run/keys/viewer-casey";
      };
    });

    assert lib.all
      (
        badTag:
        lib.any (lib.hasInfix "viewer-only tags matching tag:*-browser") (failuresOf {
          viewers.homestead.casey = {
            port = 3981;
            authKey = "/run/keys/viewer-casey";
            advertiseTags = [ badTag ];
          };
        })
      )
      [
        "tag:moot-wright"
        "tag:moot-homestead"
        "tag:wright-casey"
        "tag:egress"
        "tag:moot-lan"
      ];

    assert lib.any (lib.hasInfix "must not come from the Nix store") (failuresOf {
      viewers.homestead.casey = {
        port = 3981;
        authKey = "${pkgs.hello}/bin/hello";
      };
    });
    assert lib.any (lib.hasInfix "own dedicated authKey") (failuresOf {
      viewers.homestead = {
        casey = {
          port = 3981;
          authKey = "/run/keys/shared-viewer";
        };
        viki = {
          port = 3982;
          authKey = "/run/keys/shared-viewer";
        };
      };
    });
    assert lib.any (lib.hasInfix "not a moot-node@ authKeyFile") (failuresOf {
      viewers.homestead.casey = {
        port = 3981;
        authKey = homesteadNode.members.casey.authKeyFile;
      };
    });
    assert lib.any (lib.hasInfix "op:// reference rather than the credential provider socket path")
      (failuresOf {
        viewers.homestead.casey = {
          port = 3981;
          authKey = "/run/onepassword-credential-provider.sock";
        };
      });
    assert lib.any (lib.hasInfix "requires modules.services.onepassword-systemd-credentials.enable")
      (failuresOf {
        onePasswordEnable = false;
        viewers.homestead.casey = {
          port = 3981;
          authKey = "op://thingstead/thingstead-bootstrap/homestead-casey-browser-authkey";
        };
      });
    assert lib.any (lib.hasInfix "explicitly configured with a dedicated per-viewer bootstrap")
      (failuresOf {
        viewers.homestead.casey = {
          port = 3981;
        };
      });
    true;

  mkOfflineHomestead =
    extraModules:
    inputs.self.lib.nixcfg.mkGuest "homestead" {
      extraModules = [
        {
          repo.secretFiles = {
            global = lib.mkForce ./fixtures/moot-wright/global.nix;
            site = lib.mkForce ./fixtures/immich/site.nix;
            local = lib.mkForce ./fixtures/immich/local.nix;
          };
        }
      ]
      ++ extraModules;
    };

  mkOfflineWorkstead = inputs.self.lib.nixcfg.mkGuest "workstead" {
    extraModules = [
      {
        repo.secretFiles = {
          global = lib.mkForce ./fixtures/moot-wright/global.nix;
          site = lib.mkForce ./fixtures/immich/site.nix;
          local = lib.mkForce ./fixtures/immich/local.nix;
        };
        modules.microvm-guest.mootWright.identity.gitEmail = lib.mkForce "work@example.test";
      }
    ];
  };

  evalThingsteadPair =
    {
      homesteadExtra ? [ ],
      hostExtra ? [ ],
    }:
    let
      homestead = mkOfflineHomestead homesteadExtra;
      workstead = mkOfflineWorkstead;
      thingstead = inputs.nixpkgs.lib.nixosSystem {
        inherit (pkgs.stdenv.hostPlatform) system;
        specialArgs = {
          inherit inputs;
          nodes = {
            inherit homestead workstead;
          };
        };
        modules = [
          { nixpkgs.pkgs = pkgs; }
          inputs.microvm.nixosModules.host
          inputs.impermanence.nixosModules.impermanence
          ../modules/motd.nix
          ../modules/microvm-host
          ../modules/services/onepassword-systemd-credentials.nix
          {
            options.site.net = lib.mkOption {
              type = lib.types.attrsOf lib.types.anything;
              default = { };
            };
          }
          {
            networking.hostName = "thingstead";
            system.stateVersion = "26.05";
            fileSystems."/" = {
              device = "/dev/null";
              fsType = "ext4";
            };
            boot.loader.grub.enable = false;
            site.net = {
              svc.hosts4.ward = [ "10.9.12.5" ];
              data.hosts4 = {
                mootforge = [ "10.9.10.19" ];
                mali = [ "10.9.10.3" ];
              };
              mgmt.hosts4 = {
                thingstead = [ "10.9.8.18" ];
                mootforge = [ "10.9.8.19" ];
              };
            };
            modules.services.onepassword-systemd-credentials = {
              connectHosts = [ "https://127.0.0.1:8443" ];
              bootstrapTokenFile = "/run/op-bootstrap-token";
            };
            modules.microvm-host = {
              enable = true;
              baseZfsDataset = "rpool/test";
            };
          }
          ../hosts/thingstead/moot.nix
        ]
        ++ hostExtra;
      };
    in
    {
      inherit homestead workstead thingstead;
      hostFailures = map (a: a.message) (lib.filter (a: !a.assertion) thingstead.config.assertions);
      guestFailures = map (a: a.message) (lib.filter (a: !a.assertion) homestead.config.assertions);
    };

  caseyEnabledMembers = [
    (
      caseyMember
      // {
        browser = true;
        browserViewer = true;
      }
    )
    vikiMember
  ];

  bothEnabledMembers = [
    (
      caseyMember
      // {
        browser = true;
        browserViewer = true;
      }
    )
    (
      vikiMember
      // {
        browser = true;
        browserViewer = true;
      }
    )
  ];

  defaultPair = evalThingsteadPair { };
  caseyEnabledPair = evalThingsteadPair {
    homesteadExtra = [
      { modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers; }
    ];
    hostExtra = [
      {
        modules.microvm-host.mootViewers.homestead.casey = {
          hostname = "${caseyMember.name}-browser";
          port = caseyMember.viewerPort;
          authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
        };
      }
    ];
  };
  bothEnabledPair = evalThingsteadPair {
    homesteadExtra = [
      { modules.microvm-guest.mootWright.members = lib.mkForce bothEnabledMembers; }
    ];
    hostExtra = [
      {
        modules.microvm-host.mootViewers.homestead = {
          casey = {
            hostname = "${caseyMember.name}-browser";
            port = caseyMember.viewerPort;
            authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
          };
          viki = {
            hostname = "${vikiMember.name}-browser";
            port = vikiMember.viewerPort;
            authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-viki-browser-authkey";
          };
        };
      }
    ];
  };

  fleetIntegrationAssertions =
    let
      dHost = defaultPair.thingstead.config;
      dGuest = defaultPair.homestead.config;
      cHost = caseyEnabledPair.thingstead.config;
      cGuest = caseyEnabledPair.homestead.config;
      bHost = bothEnabledPair.thingstead.config;
      bGuest = bothEnabledPair.homestead.config;
    in
    assert defaultPair.hostFailures == [ ];
    assert defaultPair.guestFailures == [ ];
    assert dHost.modules.microvm-host.mootViewers == { };
    assert !(dHost.systemd.services ? "moot-viewer@");
    assert !(dHost.systemd.services ? "moot-viewer-firewall@");
    assert !(dHost.users.users ? "moot-viewer-homestead-casey");
    assert !(dHost.users.users ? "moot-viewer-homestead-viki");
    assert
      lib.sort lib.lessThan (
        builtins.attrNames dHost.modules.services.onepassword-systemd-credentials.consumers
      ) == [
        "moot-node@homestead"
        "moot-node@homestead-casey"
        "moot-node@homestead-viki"
        "moot-node@workstead"
      ];
    assert !dGuest.modules.microvm-guest.mootViewerGate.enable;
    assert dGuest.modules.microvm-guest.mootViewerGate.enabledMembers == [ ];
    assert
      dGuest.modules.microvm-guest.mootVm.network.ingressPorts == [
        caseyMember.splitterPort
        vikiMember.splitterPort
      ];
    assert dHost.modules.microvm-host.mootNodes.homestead.members.casey.ingressPort == 3881;
    assert dHost.modules.microvm-host.mootNodes.homestead.members.viki.ingressPort == 3882;

    assert caseyEnabledPair.hostFailures == [ ];
    assert caseyEnabledPair.guestFailures == [ ];
    assert cHost.modules.microvm-host.mootViewers.homestead.casey.port == caseyMember.viewerPort;
    assert
      cHost.modules.microvm-host.mootViewers.homestead.casey.hostname == "${caseyMember.name}-browser";
    assert
      cHost.modules.services.onepassword-systemd-credentials.consumers."moot-viewer@homestead-casey".ts-authkey
      == "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
    assert
      cHost.modules.services.onepassword-systemd-credentials.consumers."moot-node@homestead-casey".ts-authkey
      == dHost.modules.services.onepassword-systemd-credentials.consumers."moot-node@homestead-casey".ts-authkey;
    assert
      cHost.modules.services.onepassword-systemd-credentials.consumers."moot-node@workstead".ts-authkey
      == dHost.modules.services.onepassword-systemd-credentials.consumers."moot-node@workstead".ts-authkey;
    assert cGuest.modules.microvm-guest.mootViewerGate.enable;
    assert cGuest.modules.microvm-guest.mootViewerGate.ingressPorts == [ caseyMember.viewerPort ];
    assert
      cGuest.modules.microvm-guest.mootViewerGate.members.casey.viewerHost
      == "wright-casey-browser.example.ts.net";
    assert cGuest.modules.microvm-guest.mootViewerGate.members.casey.ownerLogin == caseyOwnerLogin;
    assert
      cGuest.modules.microvm-guest.mootVm.network.ingressPorts == [
        caseyMember.splitterPort
        vikiMember.splitterPort
        caseyMember.viewerPort
      ];
    assert
      cHost.systemd.services."moot-node@".serviceConfig.ExecStart
      == dHost.systemd.services."moot-node@".serviceConfig.ExecStart;
    assert
      cGuest.systemd.services."phone-splitter-casey".serviceConfig.ExecStart
      == dGuest.systemd.services."phone-splitter-casey".serviceConfig.ExecStart;
    assert !(cHost.systemd.services ? "moot-viewer@homestead-viki");
    assert !(cGuest.systemd.services ? "viewer-gate-viki");

    assert bothEnabledPair.hostFailures == [ ];
    assert bothEnabledPair.guestFailures == [ ];
    assert
      bGuest.modules.microvm-guest.mootViewerGate.ingressPorts == [
        caseyMember.viewerPort
        vikiMember.viewerPort
      ];
    assert
      bHost.modules.services.onepassword-systemd-credentials.consumers."moot-viewer@homestead-viki".ts-authkey
      == "op://thingstead/thingstead-bootstrap/synthetic-homestead-viki-browser-authkey";

    assert lib.any
      (lib.hasInfix "enables browser viewer for member casey, which has no modules.microvm-host.mootViewers.homestead.casey record")
      (evalThingsteadPair {
        homesteadExtra = [
          { modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers; }
        ];
      }).hostFailures;
    assert lib.any (lib.hasInfix "guest member casey does not have browserViewer enabled")
      (evalThingsteadPair {
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = caseyMember.viewerPort;
              authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
            };
          }
        ];
      }).hostFailures;
    assert lib.any (lib.hasInfix "explicitly configured with a dedicated per-viewer bootstrap")
      (evalThingsteadPair {
        homesteadExtra = [
          { modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers; }
        ];
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = caseyMember.viewerPort;
            };
          }
        ];
      }).hostFailures;
    assert lib.any (lib.hasInfix "not a moot-node@ 1Password reference")
      (evalThingsteadPair {
        homesteadExtra = [
          { modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers; }
        ];
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = caseyMember.viewerPort;
              authKey = "op://thingstead/thingstead-bootstrap/homestead-casey-authkey";
            };
          }
        ];
      }).hostFailures;
    assert lib.any (lib.hasInfix "disagrees with guest viewerPort")
      (evalThingsteadPair {
        homesteadExtra = [
          { modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers; }
        ];
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = 3999;
              authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
            };
          }
        ];
      }).hostFailures;
    assert lib.any (lib.hasInfix "disagrees with guest mootViewerGate viewerHost")
      (evalThingsteadPair {
        homesteadExtra = [
          {
            modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers;
            modules.microvm-guest.mootViewerGate.members.casey.viewerHost =
              lib.mkForce "other-browser.example.ts.net";
          }
        ];
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = caseyMember.viewerPort;
              authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
            };
          }
        ];
      }).hostFailures;
    assert lib.any (lib.hasInfix "disagrees with guest mootViewerGate tap addresses")
      (evalThingsteadPair {
        homesteadExtra = [
          {
            modules.microvm-guest.mootWright.members = lib.mkForce caseyEnabledMembers;
            modules.microvm-guest.mootViewerGate.tapHostAddress = lib.mkForce "10.77.0.5";
          }
        ];
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = caseyMember.viewerPort;
              authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
            };
          }
        ];
      }).hostFailures;
    assert lib.any
      (lib.hasInfix "enables browser viewer for member viki, which has no modules.microvm-host.mootViewers.homestead.viki record")
      (evalThingsteadPair {
        homesteadExtra = [
          { modules.microvm-guest.mootWright.members = lib.mkForce bothEnabledMembers; }
        ];
        hostExtra = [
          {
            modules.microvm-host.mootViewers.homestead.casey = {
              hostname = "${caseyMember.name}-browser";
              port = caseyMember.viewerPort;
              authKey = "op://thingstead/thingstead-bootstrap/synthetic-homestead-casey-browser-authkey";
            };
          }
        ];
      }).hostFailures;
    true;

  fakeOp = pkgs.writeShellScriptBin "op" ''
    set -euo pipefail
    if [ "''${1:-}" = "read" ] && [ "''${2:-}" = "--no-newline" ]; then
      case "''${3:-}" in
        op://thingstead/thingstead-bootstrap/homestead-casey-browser-authkey)
          printf '%s' 'tskey-auth-synthetic-viewer-casey-0001'
          exit 0
          ;;
        op://thingstead/thingstead-bootstrap/homestead-viki-browser-authkey)
          printf '%s' 'tskey-auth-synthetic-viewer-viki-0002'
          exit 0
          ;;
      esac
    fi
    exit 1
  '';

  dnsServer = pkgs.writers.writePython3 "viewer-test-dns" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import struct
    import sys

    bind_ip, log_path = sys.argv[1], sys.argv[2]
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.bind((bind_ip, 53))


    def parse_qname(data, offset):
        labels = []
        while offset < len(data):
            length = data[offset]
            offset += 1
            if length == 0:
                break
            labels.append(data[offset:offset + length].decode("ascii", "replace"))
            offset += length
        return ".".join(labels), offset


    while True:
        data, addr = sock.recvfrom(4096)
        if len(data) < 12:
            continue
        txid, flags, qdcount = struct.unpack("!HHH", data[:6])
        if qdcount < 1:
            continue
        qname, end = parse_qname(data, 12)
        if end + 4 > len(data):
            continue
        qtype, qclass = struct.unpack("!HH", data[end:end + 4])
        with open(log_path, "a", encoding="utf-8") as f:
            f.write(f"{qname}\n")
        resp_flags = 0x8180 | (flags & 0x0100)
        question = data[12:end + 4]
        if qtype == 1 and qclass == 1:
            header = struct.pack("!HHHHHH", txid, resp_flags, 1, 1, 0, 0)
            answer = struct.pack("!HHHLH4s", 0xC00C, 1, 1, 60, 4, socket.inet_aton("198.51.100.42"))
            sock.sendto(header + question + answer, addr)
        else:
            header = struct.pack("!HHHHHH", txid, resp_flags, 1, 0, 0, 0)
            sock.sendto(header + question, addr)
  '';

  dnsProbe = pkgs.writers.writePython3Bin "dns-probe" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import struct
    import sys

    qname = sys.argv[1]
    resolver = None
    with open("/etc/resolv.conf", encoding="utf-8") as f:
        for line in f:
            parts = line.strip().split()
            if len(parts) >= 2 and parts[0] == "nameserver":
                resolver = parts[1]
                break
    if not resolver:
        sys.exit("no nameserver in /etc/resolv.conf")

    labels = b"".join(bytes([len(p)]) + p.encode("ascii") for p in qname.rstrip(".").split(".")) + b"\x00"
    query = struct.pack("!HHHHHH", 0x1234, 0x0100, 1, 0, 0, 0) + labels + struct.pack("!HH", 1, 1)
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.settimeout(3.0)
    sock.sendto(query, (resolver, 53))
    resp, _ = sock.recvfrom(4096)
    ip = socket.inet_ntoa(resp[-4:])
    print(f"{resolver}:{ip}")
  '';

  guestEchoServer = pkgs.writers.writePython3Bin "guest-echo-server" { flakeIgnore = [ "E501" ]; } ''
    import os
    import selectors
    import signal
    import socket
    import sys

    bind_ip = sys.argv[1]
    ctrl_path = sys.argv[2]
    udp_log = sys.argv[3]
    ports = [int(p) for p in sys.argv[4:]]

    sel = selectors.DefaultSelector()
    clients = {}
    running = True


    def stop(_sig, _frame):
        global running
        running = False


    signal.signal(signal.SIGTERM, stop)
    signal.signal(signal.SIGINT, stop)

    for port in ports:
        srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        srv.bind((bind_ip, port))
        srv.listen(32)
        srv.setblocking(False)
        sel.register(srv, selectors.EVENT_READ, ("tcp_listen", port))

    udp = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    udp.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    udp.bind((bind_ip, 3981))
    udp.setblocking(False)
    sel.register(udp, selectors.EVENT_READ, ("udp", 3981))

    if os.path.exists(ctrl_path):
        os.unlink(ctrl_path)
    ctrl = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    ctrl.bind(ctrl_path)
    ctrl.listen(16)
    ctrl.setblocking(False)
    sel.register(ctrl, selectors.EVENT_READ, ("ctrl", 0))


    def drop_client(sock):
        try:
            sel.unregister(sock)
        except Exception:
            pass
        clients.pop(sock, None)
        try:
            sock.close()
        except Exception:
            pass


    while running:
        for key, _ in sel.select(timeout=0.5):
            kind, port = key.data
            sock = key.fileobj
            if kind == "tcp_listen":
                conn, _ = sock.accept()
                conn.setblocking(False)
                clients[conn] = (port, b"")
                sel.register(conn, selectors.EVENT_READ, ("tcp_client", port))
            elif kind == "tcp_client":
                try:
                    data = sock.recv(4096)
                except OSError:
                    drop_client(sock)
                    continue
                if not data:
                    drop_client(sock)
                    continue
                cport, buf = clients[sock]
                buf += data
                while b"\n" in buf:
                    line, buf = buf.split(b"\n", 1)
                    text = line.decode("utf-8", "replace").strip()
                    reply = f"ECHO:{cport}:{text}\n".encode("utf-8")
                    try:
                        sock.sendall(reply)
                    except OSError:
                        drop_client(sock)
                        buf = None
                        break
                if buf is not None:
                    clients[sock] = (cport, buf)
            elif kind == "udp":
                data, _ = sock.recvfrom(4096)
                with open(udp_log, "ab") as f:
                    f.write(data)
            elif kind == "ctrl":
                conn, _ = sock.accept()
                try:
                    cmd = conn.recv(4096).decode("utf-8", "replace").strip()
                    parts = cmd.split(" ", 2)
                    if len(parts) == 3 and parts[0] == "PUSH":
                        target_port = int(parts[1])
                        payload = f"PUSH:{target_port}:{parts[2]}\n".encode("utf-8")
                        sent = 0
                        for csock, (cport, _) in list(clients.items()):
                            if cport == target_port:
                                try:
                                    csock.sendall(payload)
                                    sent += 1
                                except OSError:
                                    drop_client(csock)
                        conn.sendall(f"OK {sent}\n".encode("utf-8"))
                    else:
                        conn.sendall(b"ERR bad-cmd\n")
                finally:
                    conn.close()
  '';

  tcpHold = pkgs.writers.writePython3Bin "tcp-hold" { flakeIgnore = [ "E501" ]; } ''
    import os
    import select
    import socket
    import sys

    ctrl_path, dst_ip, dst_port = sys.argv[1], sys.argv[2], int(sys.argv[3])
    if os.path.exists(ctrl_path):
        os.unlink(ctrl_path)

    peer = socket.create_connection((dst_ip, dst_port), timeout=2.0)
    peer.setblocking(True)

    srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    srv.bind(ctrl_path)
    os.chmod(ctrl_path, 0o666)
    srv.listen(8)


    def recv_line(timeout):
        ready, _, _ = select.select([peer], [], [], timeout)
        if not ready:
            return ("NODATA", "")
        buf = b""
        peer.settimeout(timeout)
        while b"\n" not in buf:
            chunk = peer.recv(4096)
            if not chunk:
                return ("EOF", buf.decode("utf-8", "replace").strip())
            buf += chunk
        return ("DATA", buf.split(b"\n", 1)[0].decode("utf-8", "replace").strip())


    try:
        while True:
            conn, _ = srv.accept()
            with conn:
                cmd = conn.recv(4096).decode("utf-8", "replace").strip()
                if cmd.startswith("PING "):
                    token = cmd[5:]
                    try:
                        peer.settimeout(1.0)
                        peer.sendall((token + "\n").encode("utf-8"))
                        status, text = recv_line(1.0)
                        if status == "DATA":
                            conn.sendall(f"OK {text}\n".encode("utf-8"))
                        else:
                            conn.sendall(f"ERR {status}\n".encode("utf-8"))
                    except OSError as exc:
                        conn.sendall(f"ERR {exc}\n".encode("utf-8"))
                elif cmd == "RECV":
                    try:
                        status, text = recv_line(0.5)
                        conn.sendall(f"{status} {text}\n".encode("utf-8"))
                    except OSError as exc:
                        conn.sendall(f"ERR {exc}\n".encode("utf-8"))
                elif cmd == "CLOSE":
                    conn.sendall(b"OK\n")
                    break
                else:
                    conn.sendall(b"ERR unknown\n")
    finally:
        try:
            peer.close()
        except Exception:
            pass
        try:
            srv.close()
        except Exception:
            pass
        if os.path.exists(ctrl_path):
            os.unlink(ctrl_path)
  '';

  unixCmd = pkgs.writers.writePython3Bin "unix-cmd" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import sys

    path, msg = sys.argv[1], sys.argv[2]
    sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    sock.settimeout(3.0)
    sock.connect(path)
    sock.sendall(msg.encode("utf-8"))
    out = sock.recv(4096).decode("utf-8", "replace").strip()
    sock.close()
    print(out)
  '';

  tcpOnce = pkgs.writers.writePython3Bin "tcp-once" { flakeIgnore = [ "E501" ]; } ''
    import socket
    import sys

    ip, port, token = sys.argv[1], int(sys.argv[2]), sys.argv[3]
    s = socket.create_connection((ip, port), timeout=1.0)
    s.settimeout(1.0)
    s.sendall((token + "\n").encode("utf-8"))
    data = b""
    while b"\n" not in data:
        chunk = s.recv(4096)
        if not chunk:
            break
        data += chunk
    s.close()
    line = data.decode("utf-8", "replace").strip()
    if not line:
        sys.exit(1)
    print(line)
  '';
in
assert evalAssertions;
assert fleetIntegrationAssertions;
pkgs.testers.runNixOSTest {
  name = "moot-viewer-host";

  nodes.peer = {
    networking.interfaces.eth1.ipv4.addresses = [
      {
        address = "192.168.1.2";
        prefixLength = 24;
      }
    ];
    networking.interfaces.lo.ipv4.addresses = [
      {
        address = "198.51.100.53";
        prefixLength = 32;
      }
    ];
    networking.firewall.enable = false;
    systemd.services.test-dns = {
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      serviceConfig.ExecStart = "${dnsServer} 198.51.100.53 /run/dns-queries.log";
    };
  };

  nodes.host = {
    imports = [
      inputs.microvm.nixosModules.host
      inputs.impermanence.nixosModules.impermanence
      ../modules/motd.nix
      ../modules/microvm-host
      ../modules/services/onepassword-systemd-credentials.nix
    ];

    networking.hostName = "thingstead-test";
    boot.loader.grub.enable = lib.mkForce false;
    environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
    system.activationScripts.fixPrivateStateDir = lib.stringAfter [ "createPersistentStorageDirs" ] ''
      chmod 0700 /var/lib/private 2>/dev/null || true
    '';
    networking.interfaces.eth1.ipv4.addresses = [
      {
        address = "192.168.1.1";
        prefixLength = 24;
      }
    ];
    networking.interfaces.eth1.ipv4.routes = [
      {
        address = "198.51.100.0";
        prefixLength = 24;
        via = "192.168.1.2";
      }
    ];
    networking.useNetworkd = true;
    system.stateVersion = "26.05";

    modules.services.onepassword-systemd-credentials = {
      enable = true;
      connectHosts = [ "https://127.0.0.1:8443" ];
      bootstrapTokenFile = "/run/op-bootstrap-token";
      package = fakeOp;
    };

    modules.microvm-host = {
      enable = true;
      baseZfsDataset = "rpool/test";
      mootNodeUplinks = [ "eth1" ];
      mootNodes = {
        homestead = homesteadNode;
        workstead = worksteadNode;
      };
      mootViewers = viewerConfig;
    };

    specialisation = {
      reassign-casey.configuration.modules.microvm-host.mootViewers = lib.mkForce {
        homestead = {
          casey = viewerConfig.homestead.casey // {
            port = 3991;
          };
          inherit (viewerConfig.homestead) viki;
        };
      };
      viki-only.configuration.modules.microvm-host.mootViewers = lib.mkForce {
        homestead = {
          inherit (viewerConfig.homestead) viki;
        };
      };
      no-viewers.configuration.modules.microvm-host.mootViewers = lib.mkForce { };
      viki-on-3981.configuration.modules.microvm-host.mootViewers = lib.mkForce {
        homestead = {
          casey = viewerConfig.homestead.casey // {
            port = 3991;
          };
          viki = viewerConfig.homestead.viki // {
            port = 3981;
          };
        };
      };
    };

    environment.systemPackages = [
      pkgs.caddy
      pkgs.socat
      pkgs.nftables
      pkgs.iproute2
      pkgs.util-linux
      dnsProbe
      guestEchoServer
      nonTapProbe
      realGuestGateEcho
      tcpHold
      tsPlugViewerTest
      unixCmd
      tcpOnce
    ];
  };

  testScript = ''
    import json

    peer.start()
    host.start()
    peer.wait_for_unit("test-dns.service")
    host.wait_for_unit("onepassword-credential-provider.socket")
    host.wait_for_unit("nftables.service")

    # Provide synthetic local bootstrap token and dummy keys for moot-node@.
    host.succeed("install -m 0400 /dev/null /run/op-bootstrap-token && printf 'synthetic-connect-token' > /run/op-bootstrap-token")
    host.succeed("install -d -m 0700 /run/keys")
    for name in ("homestead", "homestead-casey", "homestead-viki", "workstead"):
        host.succeed(f"printf 'tskey-auth-synthetic-node-{name}' > /run/keys/{name}-ts-authkey && chmod 0600 /run/keys/{name}-ts-authkey")

    # Install a lightweight offline MicroVM runner for homestead so microvm@homestead.service
    # and microvm-tap-interfaces@homestead.service exercise the real systemd dependency graph.
    host.succeed("ip netns add sim-guest && ip netns exec sim-guest ip link set lo up")
    host.succeed("install -d -m 0755 -o microvm -g kvm /var/lib/microvms/homestead /var/lib/microvms/homestead/runner /var/lib/microvms/homestead/runner/bin")
    host.succeed("ln -sfn /var/lib/microvms/homestead/runner /var/lib/microvms/homestead/current")
    host.succeed(
        """cat <<'EOF' > /var/lib/microvms/homestead/current/bin/tap-up
    #!/bin/sh
    set -eu
    ${pkgs.systemd}/bin/systemctl stop sim-guest-echo.service 2>/dev/null || true
    ${lib.getExe' pkgs.iproute2 "ip"} link delete mw-homestead 2>/dev/null || true
    ${lib.getExe' pkgs.iproute2 "ip"} netns exec sim-guest ${lib.getExe' pkgs.iproute2 "ip"} link delete guest0 2>/dev/null || true
    ${lib.getExe' pkgs.iproute2 "ip"} link add mw-homestead type veth peer name guest0 netns sim-guest
    ${lib.getExe' pkgs.iproute2 "ip"} link set mw-homestead up
    ${lib.getExe' pkgs.iproute2 "ip"} netns exec sim-guest ${lib.getExe' pkgs.iproute2 "ip"} addr replace 10.77.0.2/30 dev guest0
    ${lib.getExe' pkgs.iproute2 "ip"} netns exec sim-guest ${lib.getExe' pkgs.iproute2 "ip"} link set guest0 up
    ${lib.getExe' pkgs.iproute2 "ip"} netns exec sim-guest ${lib.getExe' pkgs.iproute2 "ip"} route replace default via 10.77.0.1
    ${pkgs.systemd}/bin/systemd-run --no-block --unit=sim-guest-echo -p NetworkNamespacePath=/run/netns/sim-guest \
      ${guestEchoServer}/bin/guest-echo-server 10.77.0.2 /run/sim-guest-ctrl.sock /run/guest-udp-3981 3981 3982 3991 3881 3882
    EOF
    chmod 0755 /var/lib/microvms/homestead/current/bin/tap-up"""
    )
    host.succeed(
        """cat <<'EOF' > /var/lib/microvms/homestead/current/bin/tap-down
    #!/bin/sh
    set -eu
    ${pkgs.systemd}/bin/systemctl stop sim-guest-echo.service 2>/dev/null || true
    ${lib.getExe' pkgs.iproute2 "ip"} link delete mw-homestead 2>/dev/null || true
    ${lib.getExe' pkgs.iproute2 "ip"} netns exec sim-guest ${lib.getExe' pkgs.iproute2 "ip"} link delete guest0 2>/dev/null || true
    EOF
    chmod 0755 /var/lib/microvms/homestead/current/bin/tap-down"""
    )
    host.succeed(
        """cat <<'EOF' > /var/lib/microvms/homestead/current/bin/microvm-run
    #!/bin/sh
    set -eu
    exec ${pkgs.coreutils}/bin/sleep infinity
    EOF
    chmod 0755 /var/lib/microvms/homestead/current/bin/microvm-run"""
    )
    host.succeed(
        """cat <<'EOF' > /var/lib/microvms/homestead/current/bin/microvm-shutdown
    #!/bin/sh
    exit 0
    EOF
    chmod 0755 /var/lib/microvms/homestead/current/bin/microvm-shutdown"""
    )
    host.succeed("chown -R microvm:kvm /var/lib/microvms/homestead")

    def tcp_in_ns(uid, host_ip, port, token="probe"):
        return (
            f"ip netns exec moot-homestead setpriv --reuid={uid} --regid={uid} --clear-groups "
            f"tcp-once {host_ip} {port} {token}"
        )

    def open_hold(name, uid, port):
        host.succeed("install -d -m 1777 /run/hold")
        sock = f"/run/hold/{name}.sock"
        unit = f"hold-{name}.service"
        host.succeed(f"systemctl stop {unit} 2>/dev/null || true; rm -f {sock}")
        host.succeed(
            f"systemd-run --unit={unit} -p NetworkNamespacePath=/run/netns/moot-homestead "
            f"${pkgs.util-linux}/bin/setpriv --reuid={uid} --regid={uid} --clear-groups "
            f"${tcpHold}/bin/tcp-hold {sock} 10.77.0.2 {port}"
        )
        host.wait_until_succeeds(f"test -S {sock}", timeout=15)
        return sock, unit

    def hold_ping(sock, token):
        return host.succeed(f"unix-cmd {sock} 'PING {token}'").strip()

    def hold_recv(sock):
        return host.succeed(f"unix-cmd {sock} 'RECV'").strip()

    def guest_push(port, tag):
        return host.succeed(f"unix-cmd /run/sim-guest-ctrl.sock 'PUSH {port} {tag}'").strip()

    def unit_pid(unit):
        return host.succeed(f"systemctl show -P MainPID {unit}").strip()

    def unit_ts(unit):
        return host.succeed(f"systemctl show -P ExecMainStartTimestampMonotonic {unit}").strip()

    def viewer_output_rejects():
        rules = json.loads(host.succeed("ip netns exec moot-homestead nft -j list chain inet moot-viewer output"))["nftables"]
        exprs = [r["rule"]["expr"] for r in rules if "rule" in r]
        return sum(
            e["counter"]["packets"]
            for expr in exprs
            if any("reject" in e or "drop" in e for e in expr)
            for e in expr
            if "counter" in e
        )

    def viewer_forward_drops():
        rules = json.loads(host.succeed("ip netns exec moot-homestead nft -j list chain inet moot-viewer forward"))["nftables"]
        exprs = [r["rule"]["expr"] for r in rules if "rule" in r]
        return sum(e["counter"]["packets"] for expr in exprs for e in expr if "counter" in e)

    casey_uid = int(host.succeed("id -u moot-viewer-homestead-casey").strip())
    viki_uid = int(host.succeed("id -u moot-viewer-homestead-viki").strip())
    nobody_uid = int(host.succeed("id -u nobody").strip())
    assert casey_uid != viki_uid and casey_uid > 0 and viki_uid > 0

    # 1. Fail-closed systemd dependency graph on fresh and renewed namespace.
    host.succeed("install -d /run/systemd/system/moot-viewer-firewall@homestead.service.d")
    host.succeed(
        "printf '[Service]\\nExecStart=\\nExecStart=/bin/false\\n' > "
        "/run/systemd/system/moot-viewer-firewall@homestead.service.d/99-fail.conf"
    )
    host.succeed("systemctl daemon-reload")

    # Starting microvm@homestead through the actual systemd graph must fail closed.
    host.fail("systemctl start microvm@homestead.service")
    assert host.succeed("systemctl is-failed moot-viewer-firewall@homestead.service").strip() == "failed"
    host.fail("systemctl is-active microvm@homestead.service")
    host.fail("systemctl is-active microvm-tap-interfaces@homestead.service")
    host.fail("systemctl is-active moot-viewer@homestead-casey.service")
    host.fail("systemctl is-active moot-viewer@homestead-viki.service")
    host.fail("ip netns exec moot-homestead ip link show mw-homestead")
    # Even on the fresh namespace, ExecStartPost already installed zero-viewer lockdown.
    host.succeed("ip netns exec moot-homestead nft list table inet moot-viewer")
    assert "ct mark set" not in host.succeed("ip netns exec moot-homestead nft list table inet moot-viewer")

    # Renewing the namespace while firewall is still broken stays fail-closed.
    host.succeed("systemctl restart moot-node-netns@homestead.service")
    host.wait_until_succeeds("systemctl is-failed moot-viewer-firewall@homestead.service")
    host.succeed("ip netns exec moot-homestead nft list table inet moot-viewer")
    assert "ct mark set" not in host.succeed("ip netns exec moot-homestead nft list table inet moot-viewer")
    host.fail("systemctl start microvm@homestead.service")
    host.fail("systemctl is-active microvm@homestead.service")
    host.fail("systemctl is-active microvm-tap-interfaces@homestead.service")

    # Recovery: remove fault and start ONLY microvm@homestead.service via systemd graph.
    host.succeed("rm -f /run/systemd/system/moot-viewer-firewall@homestead.service.d/99-fail.conf")
    host.succeed("systemctl daemon-reload")
    host.succeed("systemctl reset-failed moot-viewer-firewall@homestead.service")
    host.succeed("systemctl start microvm@homestead.service")

    for unit in (
        "moot-node-netns@homestead.service",
        "moot-viewer-firewall@homestead.service",
        "microvm-tap-interfaces@homestead.service",
        "microvm@homestead.service",
        "moot-node@homestead.service",
        "moot-node@homestead-casey.service",
        "moot-node@homestead-viki.service",
        "moot-viewer@homestead-casey.service",
        "moot-viewer@homestead-viki.service",
    ):
        host.wait_for_unit(unit)

    host.wait_until_succeeds("test -S /run/sim-guest-ctrl.sock")
    host.wait_until_succeeds("test -S /var/lib/private/moot-nodes/homestead-casey/localapi.sock")

    # workstead remains completely untouched by viewer rules.
    host.succeed("systemctl start moot-node-netns@workstead.service")
    host.fail("ip netns exec moot-workstead nft list table inet moot-viewer")
    host.succeed("ip netns exec moot-workstead nft list table inet moot-node")

    # Start simulated sibling proxy listeners inside moot-homestead netns.
    host.succeed(
        "systemd-run --unit=sim-proxy-1057 -p NetworkNamespacePath=/run/netns/moot-homestead "
        "socat TCP-LISTEN:1057,bind=10.77.0.1,fork,reuseaddr SYSTEM:'echo member-proxy'"
    )
    host.succeed(
        "systemd-run --unit=sim-tproxy-15001 -p NetworkNamespacePath=/run/netns/moot-homestead "
        "socat TCP-LISTEN:15001,bind=127.0.0.1,fork,reuseaddr SYSTEM:'echo tproxy'"
    )

    # 2. Baseline isolation, confinement, non-viewer paths, credentials, and DNS.
    node_pid = int(unit_pid("moot-node@homestead-casey.service"))
    node_uid = int(host.succeed(f"stat -c %u /proc/{node_pid}").strip())
    assert node_uid not in (0, casey_uid, viki_uid)

    # Positive viewer and non-viewer paths (including guest -> host proxy).
    assert host.succeed(tcp_in_ns(casey_uid, "10.77.0.2", 3981, "ok")).strip() == "ECHO:3981:ok"
    assert host.succeed(tcp_in_ns(viki_uid, "10.77.0.2", 3982, "ok")).strip() == "ECHO:3982:ok"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3881, "ok")).strip() == "ECHO:3881:ok"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3882, "ok")).strip() == "ECHO:3882:ok"
    assert host.succeed(tcp_in_ns(0, "10.77.0.2", 3881, "ok")).strip() == "ECHO:3881:ok"
    assert host.succeed(tcp_in_ns(node_uid, "10.77.0.2", 3881, "ok")).strip() == "ECHO:3881:ok"
    assert host.succeed("ip netns exec sim-guest socat -T1 - TCP:10.77.0.1:1057,connect-timeout=1 </dev/null").strip() == "member-proxy"

    # Negative isolation and confinement checks.
    before_rejects = viewer_output_rejects()
    for uid in (0, nobody_uid, node_uid):
        host.fail(tcp_in_ns(uid, "10.77.0.2", 3981))
        host.fail(tcp_in_ns(uid, "10.77.0.2", 3982))
        host.fail(tcp_in_ns(uid, "10.77.0.2", 3991))
    host.fail(tcp_in_ns(casey_uid, "10.77.0.2", 3982))
    host.fail(tcp_in_ns(viki_uid, "10.77.0.2", 3981))
    host.fail(tcp_in_ns(casey_uid, "10.77.0.2", 3881))
    host.fail(tcp_in_ns(viki_uid, "10.77.0.2", 3882))
    host.fail(tcp_in_ns(casey_uid, "10.77.0.1", 1057))
    host.fail(tcp_in_ns(casey_uid, "127.0.0.1", 15001))
    host.succeed(
        f"ip netns exec moot-homestead setpriv --reuid={casey_uid} --regid={casey_uid} --clear-groups "
        "sh -c 'echo udp-probe | socat -u - UDP:10.77.0.2:3981 || true'"
    )
    host.fail("test -s /run/guest-udp-3981")
    after_rejects = viewer_output_rejects()
    assert after_rejects >= before_rejects + 15, f"expected >= 15 rejects, got {after_rejects - before_rejects}"

    # Forwarding from host root netns blocked even with ip_forward=1.
    before_fwd = viewer_forward_drops()
    host.succeed("ip route replace 10.77.0.2/32 via 172.31.255.2 dev mn-homestead")
    host.fail("tcp-once 10.77.0.2 3981 fwd1")
    host.succeed("ip netns exec moot-homestead sysctl -qw net.ipv4.ip_forward=1")
    host.fail("tcp-once 10.77.0.2 3981 fwd2")
    host.succeed("ip netns exec moot-homestead sysctl -qw net.ipv4.ip_forward=0")
    host.succeed("ip route del 10.77.0.2/32 via 172.31.255.2 dev mn-homestead")
    after_fwd = viewer_forward_drops()
    assert after_fwd > before_fwd, f"expected forward drops to increase ({before_fwd} -> {after_fwd})"

    # Verify real moot-viewer@ services, state dirs, cmdline flags, and bootstrap DNS.
    for member, port, expected_uid in [
        ("casey", 3981, casey_uid),
        ("viki", 3982, viki_uid),
    ]:
        unit = f"moot-viewer@homestead-{member}.service"
        state_dir = f"/var/lib/moot-viewers/homestead-{member}"
        host.wait_until_succeeds(f"test -S {state_dir}/localapi.sock")
        assert host.succeed(f"stat -c %a {state_dir}").strip() == "700"
        assert int(host.succeed(f"stat -c %u {state_dir}").strip()) == expected_uid

        pid = int(unit_pid(unit))
        assert int(host.succeed(f"stat -c %u /proc/{pid}").strip()) == expected_uid
        cmdline = host.succeed(f"tr '\\0' ' ' < /proc/{pid}/cmdline")
        assert f"-hostname wright-{member}-browser " in cmdline, cmdline
        assert f"-dir {state_dir} " in cmdline, cmdline
        assert f"-https-port 443:10.77.0.2:{port} " in cmdline, cmdline
        assert "-response-header-timeout 0 " in cmdline, cmdline
        assert f"-localapi-socket {state_dir}/localapi.sock" in cmdline, cmdline
        for forbidden in ("-exit-node", "-dns-resolver", "-http-proxy", "-socks5", "-transparent-tcp", "-transparent-udp", "-advertise-tags", "-node-user-tag", "-node-users"):
            assert forbidden not in cmdline, f"unexpected {forbidden} in {cmdline}"

        resolv = host.succeed(f"nsenter -t {pid} -m -- cat /etc/resolv.conf").strip()
        assert resolv == "nameserver 198.51.100.53", f"unexpected resolv.conf: {resolv!r}"
        dns_out = host.succeed(
            f"nsenter -t {pid} -m -n -- setpriv --reuid={expected_uid} --regid={expected_uid} --clear-groups "
            f"dns-probe viewer-{member}.bootstrap.test"
        ).strip()
        assert dns_out == "198.51.100.53:198.51.100.42", f"bootstrap DNS failed: {dns_out!r}"

    peer.wait_until_succeeds("grep -q 'viewer-casey.bootstrap.test' /run/dns-queries.log")
    peer.wait_until_succeeds("grep -q 'viewer-viki.bootstrap.test' /run/dns-queries.log")

    # Exact-unit 1Password credential authorization.
    host.fail(
        "systemd-run --wait --unit=unauthorized-viewer-probe "
        "-p LoadCredential=ts-authkey:/run/onepassword-credential-provider.sock /bin/true"
    )

    # 3. Surviving-namespace generation transitions and flow provenance.
    # Open persistent TCP sessions BEFORE switching generations.
    casey_3981_sock, casey_3981_unit = open_hold("casey-3981", casey_uid, 3981)
    casey_push_sock, casey_push_unit = open_hold("casey-push", casey_uid, 3981)
    viki_3982_sock, viki_3982_unit = open_hold("viki-3982", viki_uid, 3982)
    node_3881_sock, node_3881_unit = open_hold("node-3881", node_uid, 3881)

    assert hold_ping(casey_3981_sock, "gen1") == "OK ECHO:3981:gen1"
    assert hold_ping(casey_push_sock, "gen1p") == "OK ECHO:3981:gen1p"
    assert hold_ping(viki_3982_sock, "gen1") == "OK ECHO:3982:gen1"
    assert hold_ping(node_3881_sock, "gen1") == "OK ECHO:3881:gen1"

    vm_pid_0 = unit_pid("microvm@homestead.service")
    tap_ts_0 = unit_ts("microvm-tap-interfaces@homestead.service")
    netns_ts_0 = unit_ts("moot-node-netns@homestead.service")
    node_pid_0 = unit_pid("moot-node@homestead-casey.service")
    viki_pid_0 = unit_pid("moot-viewer@homestead-viki.service")
    casey_pid_0 = unit_pid("moot-viewer@homestead-casey.service")

    # --- Transition 1: Port reassignment (casey 3981 -> 3991, viki unchanged on 3982) ---
    host.succeed("/run/booted-system/specialisation/reassign-casey/bin/switch-to-configuration switch")

    # Shared VM, netns, moot-node@, and unaffected viki viewer MUST NOT restart.
    assert unit_pid("microvm@homestead.service") == vm_pid_0
    assert unit_ts("microvm-tap-interfaces@homestead.service") == tap_ts_0
    assert unit_ts("moot-node-netns@homestead.service") == netns_ts_0
    assert unit_pid("moot-node@homestead-casey.service") == node_pid_0
    assert unit_pid("moot-viewer@homestead-viki.service") == viki_pid_0

    # casey's viewer service restarted with the new backend port 3991.
    host.wait_for_unit("moot-viewer@homestead-casey.service")
    casey_pid_1 = unit_pid("moot-viewer@homestead-casey.service")
    assert casey_pid_1 != casey_pid_0
    assert "-https-port 443:10.77.0.2:3991 " in host.succeed(f"tr '\\0' ' ' < /proc/{casey_pid_1}/cmdline")

    # Existing casey flow on retired 3981 is revoked in BOTH directions (client->guest AND guest->client).
    assert hold_ping(casey_3981_sock, "stale").startswith("ERR ")
    guest_push(3981, "revoked-frame")
    push_res = hold_recv(casey_push_sock)
    assert "revoked-frame" not in push_res, f"revoked viewer received guest push: {push_res!r}"

    # Retired port 3981 stays CLOSED to everyone even though guest is still listening on 3981.
    for uid in (casey_uid, viki_uid, 0, nobody_uid, node_uid):
        host.fail(tcp_in_ns(uid, "10.77.0.2", 3981))

    # Reassigned port 3991 is open ONLY to casey, and supports persistent established traffic.
    casey_3991_sock, casey_3991_unit = open_hold("casey-3991", casey_uid, 3991)
    assert hold_ping(casey_3991_sock, "reassigned") == "OK ECHO:3991:reassigned"
    for uid in (viki_uid, 0, nobody_uid, node_uid):
        host.fail(tcp_in_ns(uid, "10.77.0.2", 3991))

    # Unaffected viki keeps BOTH existing established flow and fresh connections on 3982.
    assert hold_ping(viki_3982_sock, "gen2") == "OK ECHO:3982:gen2"
    assert host.succeed(tcp_in_ns(viki_uid, "10.77.0.2", 3982, "fresh2")).strip() == "ECHO:3982:fresh2"

    # Existing and fresh non-viewer paths remain intact.
    assert hold_ping(node_3881_sock, "gen2") == "OK ECHO:3881:gen2"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3881, "nv2")).strip() == "ECHO:3881:nv2"
    assert host.succeed("ip netns exec sim-guest socat -T1 - TCP:10.77.0.1:1057,connect-timeout=1 </dev/null").strip() == "member-proxy"

    # --- Transition 2: Disable ONE viewer (casey removed, viki unchanged on 3982) ---
    host.succeed("/run/booted-system/specialisation/viki-only/bin/switch-to-configuration switch")

    host.fail("systemctl is-active moot-viewer@homestead-casey.service")
    assert unit_pid("microvm@homestead.service") == vm_pid_0
    assert unit_ts("microvm-tap-interfaces@homestead.service") == tap_ts_0
    assert unit_ts("moot-node-netns@homestead.service") == netns_ts_0
    assert unit_pid("moot-node@homestead-casey.service") == node_pid_0
    assert unit_pid("moot-viewer@homestead-viki.service") == viki_pid_0

    # casey's established flow on 3991 is revoked, and retired 3991 + 3981 stay closed to everyone.
    assert hold_ping(casey_3991_sock, "disabled").startswith("ERR ")
    for port in (3981, 3991):
        for uid in (casey_uid, viki_uid, 0, nobody_uid, node_uid):
            host.fail(tcp_in_ns(uid, "10.77.0.2", port))

    # Unaffected viki and non-viewer paths still work (existing + fresh).
    assert hold_ping(viki_3982_sock, "gen3") == "OK ECHO:3982:gen3"
    assert host.succeed(tcp_in_ns(viki_uid, "10.77.0.2", 3982, "fresh3")).strip() == "ECHO:3982:fresh3"
    assert hold_ping(node_3881_sock, "gen3") == "OK ECHO:3881:gen3"

    # --- Transition 3: Disable LAST viewer (mootViewers = {}, surviving namespace) ---
    host.succeed("/run/booted-system/specialisation/no-viewers/bin/switch-to-configuration switch")

    host.fail("systemctl is-active moot-viewer@homestead-viki.service")
    assert unit_pid("microvm@homestead.service") == vm_pid_0
    assert unit_ts("microvm-tap-interfaces@homestead.service") == tap_ts_0
    assert unit_ts("moot-node-netns@homestead.service") == netns_ts_0
    assert unit_pid("moot-node@homestead-casey.service") == node_pid_0

    # viki's established flow on 3982 is revoked, and ALL retired viewer ports stay locked down.
    assert hold_ping(viki_3982_sock, "last-disabled").startswith("ERR ")
    for port in (3981, 3982, 3991):
        for uid in (casey_uid, viki_uid, 0, nobody_uid, node_uid):
            host.fail(tcp_in_ns(uid, "10.77.0.2", port))

    # Non-viewer paths still work with zero regression.
    assert hold_ping(node_3881_sock, "gen4") == "OK ECHO:3881:gen4"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3881, "nv4")).strip() == "ECHO:3881:nv4"
    assert host.succeed(tcp_in_ns(nobody_uid, "10.77.0.2", 3882, "nv4")).strip() == "ECHO:3882:nv4"
    assert host.succeed("ip netns exec sim-guest socat -T1 - TCP:10.77.0.1:1057,connect-timeout=1 </dev/null").strip() == "member-proxy"

    for unit in (casey_3981_unit, casey_push_unit, casey_3991_unit, viki_3982_unit, node_3881_unit):
        host.succeed(f"systemctl stop {unit} 2>/dev/null || true")

    # 4. Disabled-default fresh start, unmarked flow revocation, and port takeover.
    # Restart microvm@homestead under no-viewers to prove clean disabled defaults.
    host.succeed("systemctl restart microvm@homestead.service")
    host.wait_for_unit("microvm@homestead.service")
    host.wait_until_succeeds("test -S /run/sim-guest-ctrl.sock")
    host.fail("ip netns exec moot-homestead nft list table inet moot-viewer")

    # Open pre-existing established connections to 3981 BEFORE viewer firewall exists
    # (one from unauthorized nobody, one unmarked from casey_uid).
    unauth_3981_sock, unauth_3981_unit = open_hold("unauth-3981", nobody_uid, 3981)
    unmarked_casey_sock, unmarked_casey_unit = open_hold("unmarked-casey", casey_uid, 3981)
    assert hold_ping(unauth_3981_sock, "pre") == "OK ECHO:3981:pre"
    assert hold_ping(unmarked_casey_sock, "pre") == "OK ECHO:3981:pre"

    # Switch back to booted generation (casey: 3981, viki: 3982) without restarting microvm@homestead.
    vm_pid_1 = unit_pid("microvm@homestead.service")
    host.succeed("/run/booted-system/bin/switch-to-configuration switch")
    assert unit_pid("microvm@homestead.service") == vm_pid_1

    # Both pre-existing unmarked flows (unauthorized AND pre-firewall casey) MUST be revoked immediately.
    assert hold_ping(unauth_3981_sock, "post").startswith("ERR ")
    assert hold_ping(unmarked_casey_sock, "post").startswith("ERR ")

    # Fresh connection from casey to 3981 is admitted with provenance mark and works.
    admitted_casey_sock, admitted_casey_unit = open_hold("admitted-casey", casey_uid, 3981)
    assert hold_ping(admitted_casey_sock, "admitted") == "OK ECHO:3981:admitted"

    # Cross-owner port takeover: reassign 3981 to viki (and casey to 3991).
    # casey's previously-admitted established flow on 3981 MUST be revoked even though
    # 3981 remains an active viewer port (now owned by viki).
    host.succeed("/run/booted-system/specialisation/viki-on-3981/bin/switch-to-configuration switch")
    assert unit_pid("microvm@homestead.service") == vm_pid_1
    assert hold_ping(admitted_casey_sock, "takeover").startswith("ERR ")
    assert host.succeed(tcp_in_ns(viki_uid, "10.77.0.2", 3981, "viki-owns-3981")).strip() == "ECHO:3981:viki-owns-3981"
    assert host.succeed(tcp_in_ns(casey_uid, "10.77.0.2", 3991, "casey-owns-3991")).strip() == "ECHO:3991:casey-owns-3991"
    host.fail(tcp_in_ns(casey_uid, "10.77.0.2", 3981))
    host.fail(tcp_in_ns(viki_uid, "10.77.0.2", 3991))

    for unit in (unauth_3981_unit, unmarked_casey_unit, admitted_casey_unit):
        host.succeed(f"systemctl stop {unit} 2>/dev/null || true")

    # 5. Combined host proxy -> host firewall -> tap -> real guest Caddy gate -> Unix socket proof.
    # Return to booted generation (casey -> 3981, viki -> 3982) and replace the plain echo listener
    # with the real lib/moot-viewer-gate.nix Caddyfile fronting /run/user/2101/mycroft-browser/selkies.sock.
    host.succeed("/run/booted-system/bin/switch-to-configuration switch")
    host.succeed("systemctl stop sim-guest-echo.service")
    host.succeed("install -d -m 0700 /run/user/2101/mycroft-browser /run/real-gate-xdg")
    host.succeed(
        "systemd-run --unit=sim-guest-selkies-echo -p NetworkNamespacePath=/run/netns/sim-guest "
        "${realGuestGateEcho}/bin/real-gate-unix-echo /run/user/2101/mycroft-browser/selkies.sock"
    )
    host.wait_until_succeeds("test -S /run/user/2101/mycroft-browser/selkies.sock", timeout=15)
    host.succeed(
        "systemd-run --unit=sim-guest-real-gate -p NetworkNamespacePath=/run/netns/sim-guest "
        "-E XDG_CONFIG_HOME=/run/real-gate-xdg -E XDG_DATA_HOME=/run/real-gate-xdg "
        "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${realGuestGateCaddyfile}"
    )
    host.wait_until_succeeds("ip netns exec sim-guest ss -Htlpn | grep -q '10.77.0.2:3981'", timeout=15)

    # Real ts-plug reverse proxy (with synthetic WhoIs) as casey's viewer UID traverses
    # table inet moot-viewer and mw-homestead (10.77.0.1 -> 10.77.0.2:3981) into real Caddy gate.
    host.succeed(
        f"ip netns exec moot-homestead setpriv --reuid={casey_uid} --regid={casey_uid} --clear-groups "
        "env TS_PLUG_TEST_UPSTREAM=10.77.0.2:3981 "
        "TS_PLUG_TEST_VIEWER_HOST=wright-casey-browser.example.ts.net "
        "TS_PLUG_TEST_OWNER_LOGIN=${caseyOwnerLogin} "
        "TS_PLUG_TEST_WRONG_LOGIN=${vikiOwnerLogin} "
        "${tsPlugViewerTest}/bin/ts-plug-viewer-test -test.v -test.run '^TestViewerProxyAgainstRealGuestGate$'"
    )

    # Sibling viewer UID running the same real ts-plug proxy toward casey's 10.77.0.2:3981
    # is rejected by host table inet moot-viewer nftables before reaching the guest gate.
    host.succeed(
        f"ip netns exec moot-homestead setpriv --reuid={viki_uid} --regid={viki_uid} --clear-groups "
        "env TS_PLUG_TEST_UPSTREAM=10.77.0.2:3981 "
        "TS_PLUG_TEST_VIEWER_HOST=wright-casey-browser.example.ts.net "
        "TS_PLUG_TEST_OWNER_LOGIN=${caseyOwnerLogin} "
        "TS_PLUG_TEST_WRONG_LOGIN=${vikiOwnerLogin} "
        "TS_PLUG_TEST_EXPECT_BLOCKED=1 "
        "${tsPlugViewerTest}/bin/ts-plug-viewer-test -test.v -test.run '^TestViewerProxyAgainstRealGuestGate$'"
    )

    # Non-tap source IP (guest local 10.77.0.2 -> 10.77.0.2:3981) spoofing owner login and X-Forwarded-For
    # is rejected with 403 by real Caddy remote_ip 10.77.0.1.
    non_tap_status = host.succeed(
        "ip netns exec sim-guest ${nonTapProbe}/bin/non-tap-gate-probe "
        "10.77.0.2 3981 wright-casey-browser.example.ts.net ${caseyOwnerLogin}"
    ).strip()
    assert non_tap_status == "403", f"non-tap probe expected 403, got {non_tap_status!r}"

    host.succeed("systemctl stop sim-guest-real-gate.service sim-guest-selkies-echo.service")
  '';
}

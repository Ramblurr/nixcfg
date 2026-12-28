{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  sshKeys = import "${pkgs.path}/nixos/tests/ssh-keys.nix" pkgs;
  moot = import ./lib/moot-failures.nix { inherit pkgs; };
  mailPki = pkgs.runCommand "moot-wright-mail-pki" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out && cd $out
    openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -days 3650 -subj /CN=test-ca -keyout ca.key -out ca.pem
    for server in imap smtp; do
      openssl req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -subj /CN=$server.example.org -keyout $server.key -out $server.csr
      printf 'subjectAltName=DNS:%s.example.org' $server > $server.san
      openssl x509 -req -in $server.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 3650 -extfile $server.san -out $server.pem
    done
  '';
  mailCa = pkgs.runCommand "moot-wright-mail-ca.pem" { } "cp ${mailPki}/ca.pem $out";
  mkMycroftServerStub =
    tag:
    pkgs.writeShellScriptBin "mycroft-server" ''
      exec ${lib.getExe pkgs.babashka} ${pkgs.writeText "mycroft-server-${tag}-stub.clj" ''
        (require '[babashka.fs :as fs] '[clojure.string :as str] '[org.httpkit.server :as http])
        (import '[java.net StandardProtocolFamily UnixDomainSocketAddress] '[java.nio.channels ServerSocketChannel])
        (let [sock   (System/getenv "MYCROFT_SOCKET")
              token  (str/trim (slurp (System/getenv "MYCROFT_PHONE_TOKEN_FILE")))
              bearer (str "Bearer " token)
              port   (parse-long (System/getenv "MYCROFT_AGENT_MCP_PORT"))]
          (fs/delete-if-exists sock)
          (http/run-server
           (fn [request]
             (if (not= bearer (get-in request [:headers "authorization"]))
               {:status 401 :body "{\"error\":\"unauthorized\"}"}
               {:status 200 :body (str "${tag} " (:uri request) " " (get-in request [:headers "x-forwarded-proto"]))}))
           {:address-finder #(UnixDomainSocketAddress/of sock)
            :channel-factory (fn [_] (ServerSocketChannel/open StandardProtocolFamily/UNIX))})
          (fs/set-posix-file-permissions sock "rw-------")
          (http/run-server (constantly {:status 200 :body "mycroft-mcp"})
                           {:ip "127.0.0.1" :port port})
          @(promise))
      ''} "$@"
    '';
  mycroftMcpStub = pkgs.writeShellScriptBin "mycroft-mcp" "exec true";
  prompts = builtins.toJSON {
    dreamerPrompt = "test dreamer";
    reflectionPrompt = "test reflection";
    mailPrompt = "test mail";
  };
  withPrompts = casey // {
    backgroundPromptsSha256 = builtins.hashString "sha256" prompts;
  };
  instructions = {
    extraText = "## Text\n\nshared text";
    extraFiles = [
      (builtins.toFile "shared.md" "## Shared\n\nshared file\n")
      (builtins.toFile "stead.md" "## Stead\n\nstead file\n")
    ];
    antigravity.extraFiles = [ (builtins.toFile "agy.md" "## Agy\n\nagy file\n") ];
  };
  rendered =
    label: extra:
    "# ${label} Defaults\n\nThese instructions apply to every ${label} session for this user.\n\n"
    + "## Text\n\nshared text\n\n## Shared\n\nshared file\n\n\n## Stead\n\nstead file\n"
    + extra;
  expectedInstructions = {
    ".config/claude/CLAUDE.md" = rendered "Claude" "";
    ".config/codex/AGENTS.md" = rendered "Codex" "";
    ".config/pi/agent/AGENTS.md" = rendered "Pi" "";
    ".config/pi-t3/agent/AGENTS.md" = rendered "Pi" "";
    ".gemini/config/AGENTS.md" = rendered "Antigravity" "\n\n## Agy\n\nagy file\n";
  };
  antigravityCli = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.antigravity-cli;
  configureText =
    c: unit:
    builtins.unsafeDiscardStringContext c.systemd.services.${unit}.serviceConfig.ExecStart.text;
  writesInstructions =
    text: lib.any (path: lib.hasInfix path text) (lib.attrNames expectedInstructions);
  mycroftStubs = tag: mycroftStubsFor tag viki;
  mycroftStubsFor = tag: secondMember: {
    modules.microvm-guest.mootWright = {
      members = lib.mkForce [
        withPrompts
        secondMember
      ];
      phone.mycroft = {
        serverPackage = mkMycroftServerStub tag // {
          supportsBackgroundTasks = true;
        };
        mcpPackage = mycroftMcpStub;
      };
    };
  };
  mkGuest =
    address: extra:
    inputs.self.lib.nixcfg.mkGuest "workstead" {
      hostPath = ./fixtures/moot-wright;
      extraModules = [
        {
          modules.microvm-guest.mootWright = {
            inherit instructions;
            homeAssistant = {
              enable = true;
              frontHostKey = sshKeys.snakeOilEd25519PublicKey;
            };
            inherit members;
            egressCa = mailCa;
            mailboxes.${casey.id} = {
              inherit address;
              imap.host = "imap.example.org";
              smtp.host = "smtp.example.org";
              extra.mycroft = {
                address = "mycroft@example.org";
                imap.host = "imap.example.org";
                smtp.host = "smtp.example.org";
              };
            };
          };
          environment.etc."pi-memory.py".source = ./fixtures/moot-wright/pi-memory.py;
          environment.systemPackages = [ pkgs.python3 ];
          microvm.mem = lib.mkForce 4096;
          microvm.vcpu = lib.mkForce 4;
        }
        extra
      ];
    };
  guest = mkGuest "casey@example.org" (mycroftStubs "mycroft");
  movedGuest = mkGuest "casey@example.com" (mycroftStubs "mycroft");
  mycroftCfg = (mkGuest "casey@example.org" { }).config;
  mycroftUnchangedGuest = mkGuest "casey@example.org" (
    mycroftStubs "mycroft"
    // {
      environment.etc."moot-wright-mycroft-noop".text = "1";
    }
  );
  mycroftUpgradedGuest = mkGuest "casey@example.org" (mycroftStubs "mycroft-v2");
  homestead = inputs.self.lib.nixcfg.mkGuest "homestead" {
    extraModules = [
      {
        repo.secretFiles = {
          global = lib.mkForce ./fixtures/moot-wright/global.nix;
          site = lib.mkForce ./fixtures/immich/site.nix;
          local = lib.mkForce ./fixtures/immich/local.nix;
        };
      }
    ];
  };
  homesteadMembers = (import ../config/moot-members.nix).homestead;
  members = lib.imap0 (
    slot: member:
    member
    // {
      phone = slot == 0;
      phoneBootstrap = slot == 0;
      backgroundPromptsSha256 = null;
    }
  ) homesteadMembers;
  viki = lib.last members;
  guestFailures =
    extra:
    let
      c = (mkGuest "casey@example.org" extra).config;
    in
    map (a: a.message) (lib.filter (a: !a.assertion) c.assertions);
  memberKey = member: "/run/keys/${member.name}-ts-authkey";
  cfg = guest.config;
  inherit (cfg.modules.microvm-guest.mootWright) name;
  inherit (cfg.modules.microvm-guest.mootVm) network;
  netns = "moot-${name}";
  owner = cfg.modules.users.primaryUser;
  record = {
    tap = {
      id = network.tapId;
      inherit (network) hostAddress guestAddress;
    };
    uplink = {
      id = "mn-${name}";
      hostAddress = "172.31.255.1";
      nodeAddress = "172.31.255.2";
    };
    endpoint = {
      address = "192.168.1.1";
      port = 41642;
      allowFrom = [ "192.168.1.2" ];
    };
    advertiseTags = [ "tag:moot-wright" ];
    authKeyFile = "/run/keys/${name}-ts-authkey";
    inherit (network) dnsResolver;
    members = lib.listToAttrs (
      map (
        member:
        lib.nameValuePair member.id {
          hostname = member.name;
          authKeyFile = memberKey member;
          inherit (member) proxyPort t3Port;
          ingressPort = if member.phone then member.splitterPort else member.t3Port;
        }
      ) members
    );
  };
  casey = lib.head members;
  memberUnit = member: "moot-node@${name}-${member.id}";
  mkBareHost =
    extra:
    (inputs.nixpkgs.lib.nixosSystem {
      inherit (pkgs.stdenv.hostPlatform) system;
      specialArgs = { inherit inputs; };
      modules = [
        { nixpkgs.pkgs = pkgs; }
        inputs.microvm.nixosModules.host
        inputs.impermanence.nixosModules.impermanence
        ../modules/motd.nix
        ../modules/microvm-host
        {
          modules.microvm-host = {
            enable = true;
            baseZfsDataset = "rpool/test";
          };
          networking.hostName = "dewey";
          system.stateVersion = "26.05";
        }
        extra
      ];
    }).config;
  bareHost = mkBareHost { };
  nodeHost =
    evaluatedConfig: nodes:
    mkBareHost {
      modules.microvm-host = {
        mootNodeUplinks = [ "eth1" ];
        mootNodes = nodes;
      };
      microvm.vms.${name} = {
        inherit evaluatedConfig;
        autostart = false;
      };
    };
  nodeFailures =
    {
      nodes ? {
        ${name} = record;
      },
      guests ? {
        ${name} = cfg;
      },
    }:
    moot.host { inherit nodes guests; };
  host = nodeHost guest { ${name} = record; };
  membersOnlyHost = nodeHost (guest.extendModules {
    modules = [ { modules.microvm-guest.mootWright.enableBaseWright = false; } ];
  }) { ${name} = record; };
  hostUnit = n: host.systemd.services.${n};
  envFile = c: c.environment.etc."moot-nodes/${name}.env".text;
  memberEnvFile = member: host.environment.etc."moot-nodes/${name}-${member.id}.env".text;
  other = lib.recursiveUpdate record {
    uplink = {
      id = "mn-other";
      hostAddress = "172.31.255.5";
      nodeAddress = "172.31.255.6";
    };
    endpoint.port = 41644;
  };
  hindsightFront = pkgs.writeText "hindsight-front.py" ''
    import json, re, ssl, sys
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    address, port, cert, key, log, bank, fact = sys.argv[1], int(sys.argv[2]), *sys.argv[3:8]
    tls = ssl.create_default_context(ssl.Purpose.CLIENT_AUTH)
    tls.load_cert_chain(cert, key)


    def record(entry):
        with open(log, "a") as f:
            f.write(json.dumps(entry) + "\n")


    def answer(path):
        named = re.match(r"^/v1/default/banks/([^/]+)/", path)
        if named and named.group(1) != bank:
            return 403, {"detail": "another member's bank"}
        if path in ("/version", "/v1/version"):
            return 200, {"api_version": "1.3.0"}
        if path.endswith("/memories/recall"):
            return 200, {"results": [{"text": fact, "type": "world"}]}
        if path.endswith("/memories"):
            return 200, {"success": True, "operation_id": "op-1"}
        if "/operations/" in path:
            return 200, {"status": "completed"}
        return 200, {}


    class Front(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def handle_request(self):
            length = int(self.headers.get("content-length", 0))
            body = self.rfile.read(length).decode() if length else ""
            path = self.path.split("?")[0]
            status, reply = answer(path)
            record({"method": self.command, "path": path, "body": body, "status": status,
                    "authorization": self.headers.get("authorization")})
            out = json.dumps(reply).encode()
            self.send_response(status)
            self.send_header("content-type", "application/json")
            self.send_header("content-length", str(len(out)))
            self.end_headers()
            self.wfile.write(out)

        do_GET = do_POST = handle_request


    class Proxy(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def do_CONNECT(self):
            if self.path != "moot-hindsight.example.ts.net:443":
                record({"method": "CONNECT", "path": self.path, "status": 403})
                self.send_error(403)
                return
            self.send_response(200)
            self.end_headers()
            Front(tls.wrap_socket(self.connection, server_side=True), self.client_address, self.server)
            self.close_connection = True


    ThreadingHTTPServer((address, port), Proxy).serve_forever()
  '';
in
assert lib.assertMsg (lib.any (lib.hasInfix "distinct host addresses") (
  moot.guest (network // { guestAddress = "10.77.0.5"; })
)) "the guest's tap addresses share one subnet";
assert lib.assertMsg (
  nodeFailures { } == [ ]
  &&
    nodeFailures {
      nodes = {
        ${name} = record;
        inherit other;
      };
    } == [ ]
) "a node record that agrees with its guest passes";
assert lib.assertMsg (
  lib.any (lib.hasInfix "disagrees with its guest on t3Port") (nodeFailures {
    nodes.${name} = record // {
      t3Port = 3781;
    };
  })
  && lib.any (lib.hasInfix "disagrees with its guest on tap.guestAddress") (nodeFailures {
    nodes.${name} = lib.recursiveUpdate record {
      tap.guestAddress = "10.77.0.1";
      tap.hostAddress = "10.77.0.2";
    };
  })
  && lib.any (lib.hasInfix "${name} has no modules.microvm-host.mootNodes record") (nodeFailures {
    nodes = { };
  })
) "the host checks every wright VM against its node record";
assert lib.assertMsg
  (
    lib.any (lib.hasInfix "share uplink ids: mn-${name}") (nodeFailures {
      guests = { };
      nodes = {
        a = record;
        b = lib.recursiveUpdate other { uplink.id = "mn-${name}"; };
      };
    })
    && lib.any (lib.hasInfix "overlapping uplink subnets: a/b") (nodeFailures {
      guests = { };
      nodes = {
        a = record;
        b = lib.recursiveUpdate other { uplink.prefixLength = 28; };
      };
    })
    && lib.any (lib.hasInfix "share endpoints: 192.168.1.1:41642") (nodeFailures {
      guests = { };
      nodes = {
        a = record;
        b = lib.recursiveUpdate other { endpoint.port = 41642; };
      };
    })
    && lib.any (lib.hasInfix "uplink overlaps its tap") (nodeFailures {
      guests = { };
      nodes.a = lib.recursiveUpdate record {
        uplink = {
          hostAddress = "10.77.0.1";
          nodeAddress = "10.77.0.2";
        };
      };
    })
  )
  "node uplinks need unique ids and disjoint subnets, apart from their taps, and nodes unique endpoints";
assert lib.assertMsg (lib.all
  (
    u:
    u.serviceConfig.NetworkNamespacePath == "/run/netns/${netns}"
    && builtins.elem "moot-node-netns@${name}.service" u.bindsTo
    && builtins.elem "moot-node-netns@${name}.service" u.after
    && u.overrideStrategy == "asDropin"
  )
  [
    (hostUnit "microvm@${name}")
    (hostUnit "microvm-tap-interfaces@${name}")
  ]
) "the VM and its tap live in the node's namespace";
assert lib.assertMsg (
  builtins.elem "nftables.service" (hostUnit "moot-node-netns@").bindsTo
  && builtins.elem "moot-node@${name}.service" (hostUnit "microvm@${name}").wants
) "the node's namespace stops with the host firewall, and the VM pulls in its node";
assert lib.assertMsg (
  lib.hasInfix "MOOT_ADVERTISE_TAGS=tag:moot-wright\n" (envFile host)
  && lib.hasInfix "MOOT_ADVERTISE_TAGS=\n" (
    envFile (
      nodeHost guest {
        ${name} = record // {
          advertiseTags = [ ];
        };
      }
    )
  )
) "a pre-tagged auth key starts the node without tags";
assert lib.assertMsg (
  lib.any (lib.hasInfix "disagrees with its guest on its members") (nodeFailures {
    nodes.${name} = lib.recursiveUpdate record { members.${casey.id}.t3Port = 3790; };
  })
  && lib.any (lib.hasInfix "share proxy ports: 1056") (nodeFailures {
    guests = { };
    nodes.a = lib.recursiveUpdate record { members.${casey.id}.proxyPort = 1056; };
  })
  && lib.any (lib.hasInfix "share node names: a-x") (nodeFailures {
    guests = { };
    nodes = {
      a = lib.recursiveUpdate record {
        members.x = {
          hostname = "x";
          authKeyFile = "/run/keys/x";
          proxyPort = 1070;
          t3Port = 3790;
        };
      };
      a-x = other;
    };
  })
) "member nodes agree with the guest's members and clash with nothing";
assert lib.assertMsg (lib.all (
  member:
  let
    u = hostUnit (memberUnit member);
  in
  u.serviceConfig.NetworkNamespacePath == "/run/netns/${netns}"
  && builtins.elem "moot-node-netns@${name}.service" u.bindsTo
  && builtins.elem "${memberUnit member}.service" (hostUnit "microvm@${name}").wants
  && lib.hasInfix "MOOT_TRANSPARENT=\n" (memberEnvFile member)
  && lib.hasInfix "MOOT_HOSTNAME=${member.name}\n" (memberEnvFile member)
) members) "member nodes live in the stead's namespace, start with its VM, and capture nothing";
assert lib.assertMsg (
  lib.hasInfix "MOOT_TRANSPARENT=127.0.0.1:15001\n" (envFile host)
  && lib.hasInfix "MOOT_PROXY_PORTS=${lib.concatMapStringsSep "," toString ([ 1056 ] ++ map (m: m.proxyPort) members)}\n" (
    envFile host
  )
) "only the stead's own node captures, and its namespace admits every member proxy";
assert lib.assertMsg (
  envFile membersOnlyHost
  == lib.replaceStrings [ "MOOT_T3_PORT=3780\n" ] [ "MOOT_T3_PORT=\n" ] (envFile host)
  && lib.all (
    m: membersOnlyHost.environment.etc."moot-nodes/${name}-${m.id}.env".text == memberEnvFile m
  ) members
) "turning off the base wright leaves the node's proxy, capture and member routes unchanged";
assert lib.assertMsg (
  !bareHost.networking.nftables.enable
  && !(bareHost.networking.nftables.tables ? moot-nodes)
  && !(bareHost.boot.kernel.sysctl ? "net.ipv4.conf.all.forwarding")
) "a host without node records keeps its firewall and sysctls";
assert lib.assertMsg
  (
    casey.phone
    && !viki.phone
    && lib.hasInfix "MOOT_T3_PORT=${toString casey.splitterPort}\n" (memberEnvFile casey)
    && lib.hasInfix "MOOT_T3_PORT=${toString viki.t3Port}\n" (memberEnvFile viki)
    &&
      network.ingressPorts == [
        3780
        casey.splitterPort
        viki.t3Port
      ]
    && lib.any (lib.hasInfix "disagrees with its guest on its members") (nodeFailures {
      nodes.${name} = lib.recursiveUpdate record { members.${casey.id}.ingressPort = casey.t3Port; };
    })
  )
  "a member node with the phone on goes to the member's splitter, and one without to T3, as the guest agrees";
assert lib.assertMsg (
  let
    failures = guestFailures {
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          casey
          (viki // { splitterPort = casey.t3Port; })
        ];
        phone.mycroft = {
          serverPackage = lib.mkForce null;
          mcpPackage = lib.mkForce null;
        };
      };
    };
    badBackground = guestFailures {
      time.timeZone = lib.mkForce null;
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          (withPrompts // { phoneBootstrap = false; })
          viki
        ];
        phone.mycroft.serverPackage = mkMycroftServerStub "old";
      };
    };
    noPhoneWithoutPkgs = guestFailures {
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          (casey // { phone = false; })
          viki
        ];
        phone.mycroft = {
          serverPackage = lib.mkForce null;
          mcpPackage = lib.mkForce null;
        };
      };
    };
    browserMissingPkgs = guestFailures {
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          (casey // { browser = true; })
          viki
        ];
        browser = {
          package = lib.mkForce null;
          selkiesPackage = lib.mkForce null;
        };
      };
    };
    noBrowserWithoutPkgs = guestFailures {
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          (casey // { browser = false; })
          (viki // { browser = false; })
        ];
        browser = {
          package = lib.mkForce null;
          selkiesPackage = lib.mkForce null;
        };
      };
    };
    viewerPortClash = guestFailures {
      modules.microvm-guest.mootWright.members = lib.mkForce [
        casey
        (viki // { viewerPort = casey.splitterPort; })
      ];
    };
    viewerDupPortClash = guestFailures {
      modules.microvm-guest.mootWright.members = lib.mkForce [
        casey
        (viki // { inherit (casey) viewerPort; })
      ];
    };
    viewerWithoutBrowser = guestFailures {
      modules.microvm-guest.mootWright.members = lib.mkForce [
        (
          casey
          // {
            phone = true;
            browser = false;
            browserViewer = true;
          }
        )
        viki
      ];
    };
    viewerWithoutPhone = guestFailures {
      modules.microvm-guest.mootWright.members = lib.mkForce [
        casey
        (
          viki
          // {
            phone = false;
            browser = true;
            browserViewer = true;
          }
        )
      ];
    };
    viewerMissingOwnerLogin = guestFailures {
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          (
            casey
            // {
              phone = true;
              browser = true;
              browserViewer = true;
            }
          )
          viki
        ];
        browser.viewerOwnerLogins = lib.mkForce {
          "viki@passkey" = "viki";
        };
      };
    };
    viewerDuplicateOwnerLogin = guestFailures {
      modules.microvm-guest.mootWright = {
        members = lib.mkForce [
          (
            casey
            // {
              phone = true;
              browser = true;
              browserViewer = true;
            }
          )
          viki
        ];
        browser.viewerOwnerLogins = lib.mkForce {
          "Ramblurr@github" = "casey";
          "casey-alt@example.test" = "casey";
        };
      };
    };
    browserWithoutPhoneOrViewer = guestFailures {
      modules.microvm-guest.mootWright.members = lib.mkForce [
        (
          casey
          // {
            phone = true;
            browser = true;
            browserViewer = false;
          }
        )
        (
          viki
          // {
            phone = false;
            browser = true;
            browserViewer = false;
          }
        )
      ];
    };
  in
  lib.any (lib.hasInfix "share ports: ${toString casey.t3Port}") failures
  && lib.any (lib.hasInfix "mootWright.phone.mycroft.serverPackage is null") failures
  && lib.any (lib.hasInfix "mootWright.phone.mycroft.mcpPackage is null") failures
  && lib.any (lib.hasInfix "require phone and phoneBootstrap") badBackground
  && lib.any (lib.hasInfix "require a configured time.timeZone") badBackground
  && lib.any (lib.hasInfix "require a server with pair --check-ready") badBackground
  && noPhoneWithoutPkgs == [ ]
  && lib.any (lib.hasInfix "mootWright.browser.package is null") browserMissingPkgs
  && lib.any (lib.hasInfix "mootWright.browser.selkiesPackage is null") browserMissingPkgs
  && noBrowserWithoutPkgs == [ ]
  && lib.any (lib.hasInfix "share ports: ${toString casey.splitterPort}") viewerPortClash
  && lib.any (lib.hasInfix "share ports: ${toString casey.viewerPort}") viewerDupPortClash
  && lib.any (lib.hasInfix "browserViewer requires both browser and phone") viewerWithoutBrowser
  && lib.any (lib.hasInfix "browserViewer requires both browser and phone") viewerWithoutPhone
  && lib.any (lib.hasInfix "browserViewer requires a unique owner login mapping") viewerMissingOwnerLogin
  && lib.any (lib.hasInfix "browserViewer requires a unique owner login mapping") viewerDuplicateOwnerLogin
  && browserWithoutPhoneOrViewer == [ ]
) "phone, browser and viewer members enforce dependencies, owner mappings and port uniqueness";
assert lib.assertMsg
  (
    let
      c = homestead.config;
      browserGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            (casey // { browser = true; })
            viki
          ];
        }).config;
      bothBrowserGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            (casey // { browser = true; })
            (viki // { browser = true; })
          ];
        }).config;
      vikiOnlyBrowserGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            casey
            (viki // { browser = true; })
          ];
        }).config;
      browserPkgs = browserGuest.nixpkgs.pkgs;
      displayUnit = browserGuest.systemd.user.services."mycroft-browser-display-${casey.id}";
      daemonUnit = browserGuest.systemd.user.services."mycroft-browser-${casey.id}";
      caseyRuntime = "/run/user/${toString casey.uid}/mycroft-browser";
      caseyWayland = "${caseyRuntime}/wayland";
      caseyBrowserEnv = browserGuest.environment.etc."moot-wright/${casey.name}-browser.env".text;
      caseyEnv = browserGuest.environment.etc."moot-wright/${casey.name}.env".text;
      vikiEnv = browserGuest.environment.etc."moot-wright/${viki.name}.env".text;
    in
    lib.all (m: !m.browser) homesteadMembers
    && !(lib.any (lib.hasPrefix "mycroft-browser") (lib.attrNames c.systemd.user.services))
    && !(lib.any (m: c.environment.etc ? "moot-wright/${m.name}-browser.env") homesteadMembers)
    && !(lib.hasInfix "MYCROFT_BROWSER_" c.environment.extraInit)
    && lib.all (
      m: !(lib.elem c.nixpkgs.pkgs.mycroft-browser c.users.users.${m.name}.packages)
    ) homesteadMembers
    && !(browserGuest.systemd.user.services ? "mycroft-browser-display-${viki.id}")
    && !(browserGuest.systemd.user.services ? "mycroft-browser-${viki.id}")
    && displayUnit.unitConfig.ConditionUser == casey.name
    && daemonUnit.unitConfig.ConditionUser == casey.name
    && displayUnit.environment.XDG_RUNTIME_DIR == caseyWayland
    && daemonUnit.bindsTo == [ "mycroft-browser-display-${casey.id}.service" ]
    && daemonUnit.after == [ "mycroft-browser-display-${casey.id}.service" ]
    && displayUnit.wants == [ "mycroft-browser-${casey.id}.service" ]
    &&
      daemonUnit.restartTriggers == [
        browserGuest.environment.etc."moot-wright/${casey.name}-browser.env".source
      ]
    && lib.hasInfix "--unix-socket ${caseyRuntime}/selkies.sock" displayUnit.serviceConfig.ExecStart
    && lib.hasInfix "--wayland=true" displayUnit.serviceConfig.ExecStart
    && lib.hasInfix "--auto-gpu=false" displayUnit.serviceConfig.ExecStart
    && lib.hasInfix "--use-cpu=true" displayUnit.serviceConfig.ExecStart
    && lib.hasInfix "--encoder h264enc" displayUnit.serviceConfig.ExecStart
    && lib.hasInfix "--frame-ancestors \"'none'\"" displayUnit.serviceConfig.ExecStart
    && !(lib.hasInfix "--port" displayUnit.serviceConfig.ExecStart)
    && !(lib.hasInfix "--https-port" displayUnit.serviceConfig.ExecStart)
    && !(lib.hasInfix "--public" displayUnit.serviceConfig.ExecStart)
    && daemonUnit.serviceConfig.ExecStart == lib.getExe' browserPkgs.mycroft-browser "browser-daemon"
    &&
      bothBrowserGuest.systemd.user.units."mycroft-browser-display-${viki.id}.service".text
      == vikiOnlyBrowserGuest.systemd.user.units."mycroft-browser-display-${viki.id}.service".text
    &&
      bothBrowserGuest.systemd.user.units."mycroft-browser-${viki.id}.service".text
      == vikiOnlyBrowserGuest.systemd.user.units."mycroft-browser-${viki.id}.service".text
    && browserGuest.environment.etc ? "moot-wright/${casey.name}-browser.env"
    && !(browserGuest.environment.etc ? "moot-wright/${viki.name}-browser.env")
    && lib.hasInfix "HTTPS_PROXY=http://${network.hostAddress}:${toString casey.proxyPort}\n" caseyBrowserEnv
    && lib.hasInfix "XDG_RUNTIME_DIR=${caseyWayland}\n" caseyBrowserEnv
    && lib.hasInfix "WAYLAND_DISPLAY=wayland-1\n" caseyBrowserEnv
    && lib.hasInfix "MOZ_ENABLE_WAYLAND=1\n" caseyBrowserEnv
    && lib.hasInfix "MYCROFT_BROWSER_STATE_DIR=/home/${casey.name}/.local/state/mycroft-browser\n" caseyBrowserEnv
    && lib.hasInfix "MYCROFT_BROWSER_RUNTIME_DIR=${caseyRuntime}\n" caseyBrowserEnv
    && lib.hasInfix "MYCROFT_BROWSER_WORKSPACE_DIR=/home/${casey.name}/mycroft/${casey.id}/workspace\n" caseyBrowserEnv
    && !(lib.hasInfix "SWAMP_API_KEY" caseyBrowserEnv)
    && !(lib.hasInfix "MYCROFT_PHONE_TOKEN_FILE" caseyBrowserEnv)
    && !(lib.hasInfix "MISTRAL_API_KEY" caseyBrowserEnv)
    && lib.hasInfix "MYCROFT_BROWSER_WORKSPACE_DIR=/home/${casey.name}/mycroft/${casey.id}/workspace\n" caseyEnv
    && !(lib.hasInfix "MYCROFT_BROWSER_" vikiEnv)
    && lib.elem browserPkgs.mycroft-browser browserGuest.users.users.${casey.name}.packages
    && !(lib.elem browserPkgs.mycroft-browser browserGuest.users.users.${viki.name}.packages)
    && lib.elem browserPkgs.mycroft-browser browserGuest.systemd.services."t3-${casey.name}".path
    && !(lib.elem browserPkgs.mycroft-browser browserGuest.systemd.services."t3-${viki.name}".path)
    &&
      browserGuest.modules.microvm-guest.mootVm.network.ingressPorts
      == mycroftCfg.modules.microvm-guest.mootVm.network.ingressPorts
    &&
      browserGuest.systemd.services."phone-splitter-${casey.id}".serviceConfig.ExecStart
      == mycroftCfg.systemd.services."phone-splitter-${casey.id}".serviceConfig.ExecStart
  )
  "browser and Selkies services stay disabled by default and isolate enabled members without exposing viewer ingress";
assert lib.assertMsg
  (
    let
      c = homestead.config;
      caseyBrowserOnly = casey // {
        phone = true;
        browser = true;
        browserViewer = false;
      };
      caseyViewer = caseyBrowserOnly // {
        browserViewer = true;
      };
      vikiBrowserOnly = viki // {
        phone = true;
        browser = true;
        browserViewer = false;
      };
      vikiViewer = vikiBrowserOnly // {
        browserViewer = true;
      };
      browserOnlyGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            caseyBrowserOnly
            vikiBrowserOnly
          ];
        }).config;
      caseyViewerGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            caseyViewer
            vikiBrowserOnly
          ];
        }).config;
      bothViewerGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            caseyViewer
            vikiViewer
          ];
        }).config;
      vikiViewerGuest =
        (mkGuest "casey@example.org" {
          modules.microvm-guest.mootWright.members = lib.mkForce [
            caseyBrowserOnly
            vikiViewer
          ];
        }).config;
      caseyOrigin = "https://${casey.name}-browser.example.ts.net";
      caseyUrl = "${caseyOrigin}/";
      vikiOrigin = "https://${viki.name}-browser.example.ts.net";
      vikiUrl = "${vikiOrigin}/";
      caseyDisplay = caseyViewerGuest.systemd.user.services."mycroft-browser-display-${casey.id}";
      vikiDisplay = caseyViewerGuest.systemd.user.services."mycroft-browser-display-${viki.id}";
      caseyServer = caseyViewerGuest.systemd.services."mycroft-server-${casey.id}";
      vikiServer = caseyViewerGuest.systemd.services."mycroft-server-${viki.id}";
      caseyEnv = caseyViewerGuest.environment.etc."moot-wright/${casey.name}.env".text;
      caseyBrowserEnv = caseyViewerGuest.environment.etc."moot-wright/${casey.name}-browser.env".text;
    in
    lib.all (m: !m.browserViewer && m.viewerPort == m.splitterPort + 100) homesteadMembers
    && !c.modules.microvm-guest.mootViewerGate.enable
    && c.modules.microvm-guest.mootViewerGate.enabledMembers == [ ]
    && c.modules.microvm-guest.mootViewerGate.ingressPorts == [ ]
    && !(lib.any (lib.hasPrefix "viewer-gate-") (lib.attrNames c.systemd.services))
    && !(lib.any (lib.hasPrefix "viewer-gate-") (lib.attrNames c.systemd.sockets))
    && !(c.networking.nftables.tables ? moot-viewer-gate)
    && lib.all (
      m: !(c.systemd.services."mycroft-server-${m.id}".environment ? MYCROFT_BROWSER_VIEWER_URL)
    ) homesteadMembers
    && !browserOnlyGuest.modules.microvm-guest.mootViewerGate.enable
    && !(
      browserOnlyGuest.systemd.user.services."mycroft-browser-display-${casey.id}".environment
        ? SELKIES_ALLOWED_ORIGINS
    )
    && !(
      browserOnlyGuest.systemd.services."mycroft-server-${casey.id}".environment
        ? MYCROFT_BROWSER_VIEWER_URL
    )
    && caseyViewerGuest.modules.microvm-guest.mootViewerGate.enable
    && caseyViewerGuest.modules.microvm-guest.mootViewerGate.ingressPorts == [ casey.viewerPort ]
    &&
      caseyViewerGuest.modules.microvm-guest.mootViewerGate.members.casey.ownerLogin == "Ramblurr@github"
    &&
      caseyViewerGuest.modules.microvm-guest.mootViewerGate.members.casey.socketPath
      == "/run/user/${toString casey.uid}/mycroft-browser/selkies.sock"
    && !(caseyViewerGuest.modules.microvm-guest.mootViewerGate.members ? ${viki.id})
    &&
      caseyViewerGuest.modules.microvm-guest.mootVm.network.ingressPorts == [
        3780
        casey.splitterPort
        viki.splitterPort
        casey.viewerPort
      ]
    && caseyViewerGuest.systemd.services ? "viewer-gate-${casey.id}"
    && caseyViewerGuest.systemd.sockets ? "viewer-gate-${casey.id}"
    && !(caseyViewerGuest.systemd.services ? "viewer-gate-${viki.id}")
    && !(caseyViewerGuest.systemd.sockets ? "viewer-gate-${viki.id}")
    && caseyViewerGuest.networking.nftables.tables ? moot-viewer-gate
    && caseyDisplay.environment.SELKIES_ALLOWED_ORIGINS == caseyOrigin
    && !(vikiDisplay.environment ? SELKIES_ALLOWED_ORIGINS)
    && caseyServer.environment.MYCROFT_BROWSER_VIEWER_URL == caseyUrl
    && !(vikiServer.environment ? MYCROFT_BROWSER_VIEWER_URL)
    && !(lib.hasInfix "MYCROFT_BROWSER_VIEWER_URL" caseyEnv)
    && !(lib.hasInfix "SELKIES_ALLOWED_ORIGINS" caseyEnv)
    && !(lib.hasInfix "MYCROFT_BROWSER_VIEWER_URL" caseyBrowserEnv)
    && !(lib.hasInfix "SELKIES_ALLOWED_ORIGINS" caseyBrowserEnv)
    && !(lib.hasInfix "MYCROFT_BROWSER_VIEWER_URL" caseyViewerGuest.environment.extraInit)
    && !(lib.hasInfix "SELKIES_ALLOWED_ORIGINS" caseyViewerGuest.environment.extraInit)
    && !(caseyViewerGuest.systemd.services."t3-${casey.name}".environment ? MYCROFT_BROWSER_VIEWER_URL)
    && !(caseyViewerGuest.systemd.services."t3-${casey.name}".environment ? SELKIES_ALLOWED_ORIGINS)
    && !(
      caseyViewerGuest.systemd.services."phone-splitter-${casey.id}".environment
        ? MYCROFT_BROWSER_VIEWER_URL
    )
    && !(
      caseyViewerGuest.systemd.user.services."mycroft-browser-${casey.id}".environment
        ? SELKIES_ALLOWED_ORIGINS
    )
    &&
      caseyViewerGuest.systemd.services."phone-splitter-${casey.id}".serviceConfig.ExecStart
      == mycroftCfg.systemd.services."phone-splitter-${casey.id}".serviceConfig.ExecStart
    &&
      caseyViewerGuest.systemd.user.units."mycroft-browser-display-${casey.id}.service".text
      != browserOnlyGuest.systemd.user.units."mycroft-browser-display-${casey.id}.service".text
    &&
      caseyViewerGuest.systemd.units."mycroft-server-${casey.id}.service".text
      != browserOnlyGuest.systemd.units."mycroft-server-${casey.id}.service".text
    && bothViewerGuest.modules.microvm-guest.mootViewerGate.members.viki.ownerLogin == "viki@passkey"
    &&
      bothViewerGuest.systemd.user.services."mycroft-browser-display-${viki.id}".environment.SELKIES_ALLOWED_ORIGINS
      == vikiOrigin
    &&
      bothViewerGuest.systemd.services."mycroft-server-${viki.id}".environment.MYCROFT_BROWSER_VIEWER_URL
      == vikiUrl
    &&
      bothViewerGuest.systemd.user.units."mycroft-browser-display-${viki.id}.service".text
      == vikiViewerGuest.systemd.user.units."mycroft-browser-display-${viki.id}.service".text
    &&
      bothViewerGuest.systemd.user.units."mycroft-browser-${viki.id}.service".text
      == vikiViewerGuest.systemd.user.units."mycroft-browser-${viki.id}.service".text
    &&
      bothViewerGuest.systemd.units."mycroft-server-${viki.id}.service".text
      == vikiViewerGuest.systemd.units."mycroft-server-${viki.id}.service".text
    &&
      bothViewerGuest.systemd.units."viewer-gate-${viki.id}.service".text
      == vikiViewerGuest.systemd.units."viewer-gate-${viki.id}.service".text
    &&
      bothViewerGuest.systemd.units."viewer-gate-${viki.id}.socket".text
      == vikiViewerGuest.systemd.units."viewer-gate-${viki.id}.socket".text
  )
  "browser viewer gates stay disabled by default and wire per-member origin, URL, owner auth and ingress without cross-member unit churn";
assert lib.assertMsg (
  let
    c = homestead.config;
  in
  !(c.users.users ? homestead)
  && !(c.users.groups ? homestead)
  && !(c.systemd.services ? t3-homestead)
  && !(c.systemd.services ? moot-wright-config)
  && !(c.systemd.services ? "user@2001")
  && !(c.environment.etc ? "moot-wright/homestead.env")
  && c.nix.settings.allowed-users == [ "root" ]
  &&
    c.modules.microvm-guest.mootVm.network.ingressPorts == [
      3881
      3882
    ]
  && c.modules.microvm-guest.vsockOnlySsh
  &&
    c.modules.microvm-guest.mootWright.mcpServers.home-assistant.url
    == "https://moot-ha.example.ts.net/api/webhook/mcp_homestead"
  && lib.all (
    m:
    c.users.users.${m.name}.uid == m.uid
    && c.users.users.${m.name}.linger
    && c.systemd.services."t3-${m.name}".serviceConfig.User == m.name
    && c.systemd.services."phone-splitter-${m.id}".serviceConfig.User == m.name
    && c.systemd.services."mycroft-server-${m.id}".serviceConfig.User == m.name
  ) homesteadMembers
) "homestead runs only the two member wrights and keeps root recovery and Home Assistant";
assert lib.assertMsg (
  let
    services = homestead.config.systemd.services;
    openaiModels = (import ../modules/dev/llms/models.nix).cliproxy.openai;
  in
  lib.all (
    m:
    let
      service = services."mycroft-server-${m.id}";
      env = service.environment;
    in
    env.MYCROFT_BOOTSTRAP_PROVIDER == "pi"
    && env.MYCROFT_BOOTSTRAP_MODEL == "cliproxy/gpt-6.3-astra"
    && env.MYCROFT_BOOTSTRAP_MAIN_OPTIONS == "thinking=low"
    && env.MYCROFT_BOOTSTRAP_BACKGROUND_OPTIONS == "thinking=medium"
    && builtins.elem env.MYCROFT_BOOTSTRAP_MODEL (map (model: "cliproxy/${model.id}") openaiModels)
    && env.MYCROFT_BACKGROUND_TASKS_FILE == "/run/mycroft-server-${m.id}/background-tasks.json"
    && lib.hasInfix "mycroft-background.py" service.serviceConfig.ExecStartPre.text
    && env.MYCROFT_MAIN_THREAD_FILE == "/home/${m.name}/mycroft/${m.id}/main-thread"
  ) homesteadMembers
) "each homestead phone prepares its own main thread and background tasks with a catalog model";
assert lib.assertMsg (
  let
    bootstrap = mycroftCfg.systemd.services.mycroft-server-casey;
  in
  bootstrap.environment.MYCROFT_BOOTSTRAP_PROVIDER == "pi"
  && !(bootstrap.environment ? MYCROFT_BACKGROUND_TASKS_FILE)
  && !(lib.hasInfix "mycroft-background.py" bootstrap.serviceConfig.ExecStartPre.text)
  && !(lib.hasInfix "MYCROFT_SOCKET=" mycroftCfg.environment.extraInit)
) "phone bootstrap without a prompt pin still waits for the first send";
assert lib.assertMsg (
  let
    mixed =
      (mkGuest "casey@example.org" (mycroftStubsFor "mycroft" (viki // { phone = true; }))).config;
    caseyServer = mixed.systemd.services.mycroft-server-casey;
    vikiServer = mixed.systemd.services.mycroft-server-viki;
    socketExports = lib.filter (lib.hasInfix "export MYCROFT_SOCKET=") (
      lib.splitString "\n" mixed.environment.extraInit
    );
  in
  caseyServer.environment.MYCROFT_BACKGROUND_TASKS_FILE
  == "/run/mycroft-server-casey/background-tasks.json"
  && lib.hasInfix "mycroft-background.py" caseyServer.serviceConfig.ExecStartPre.text
  && !(vikiServer.environment ? MYCROFT_BACKGROUND_TASKS_FILE)
  && !(lib.hasInfix "mycroft-background.py" vikiServer.serviceConfig.ExecStartPre.text)
  && lib.length socketExports == 1
  && lib.hasInfix "/run/mycroft-server-casey/phone.sock" (lib.head socketExports)
) "with both phones enabled only the pinned member prepares tasks and gets the login socket";
assert lib.assertMsg
  (
    let
      mycroftPkgs = mycroftCfg.nixpkgs.pkgs;
      expectedCaseyCaddyfile = mycroftPkgs.writeText "phone-splitter-${casey.id}.caddyfile" ''
        {
          admin off
          persist_config off
          auto_https off
          servers {
            trusted_proxies static ${network.hostAddress}/32
          }
        }

        http://:${toString casey.splitterPort} {
          bind fd/3
          handle /mycroft/* {
            request_body {
              max_size 50MiB
            }
            reverse_proxy unix//run/mycroft-server-${casey.id}/phone.sock
          }
          handle {
            reverse_proxy ${network.guestAddress}:${toString casey.t3Port}
          }
        }
      '';
      expectedCaseyClaudeState = (mycroftPkgs.formats.json { }).generate "managed.json" {
        mcpServers = {
          code-search = {
            type = "http";
            url = "https://moot-src.example.ts.net/mcp/read";
          };
          home-assistant = {
            type = "http";
            url = "https://moot-ha.example.ts.net/api/webhook/mcp_${name}";
          };
          mycroft = {
            type = "stdio";
            command = lib.getExe mycroftPkgs.mycroft-mcp;
            args = [
              "--port"
              (toString casey.phoneMcpPort)
            ];
          };
        };
      };
      caseyUnit = mycroftCfg.systemd.services."mycroft-server-${casey.id}";
      caseyUrl = "https://${casey.name}.example.ts.net/mycroft";
    in
    mycroftCfg.systemd.services."phone-splitter-${casey.id}".serviceConfig.ExecStart
    == "${lib.getExe mycroftPkgs.caddy} run --adapter caddyfile --config ${expectedCaseyCaddyfile}"
    && mycroftCfg.systemd.services."phone-splitter-${casey.id}".serviceConfig.User == casey.name
    &&
      mycroftCfg.systemd.sockets."phone-splitter-${casey.id}".socketConfig.ListenStream
      == "${network.guestAddress}:${toString casey.splitterPort}"
    && !(mycroftCfg.systemd.user.services ? "mycroft-server-${casey.id}")
    && !(mycroftCfg.systemd.services ? "phone-splitter-${viki.id}")
    && !(mycroftCfg.systemd.sockets ? "phone-splitter-${viki.id}")
    && !(mycroftCfg.systemd.services ? "mycroft-server-${viki.id}")
    && !(mycroftCfg.systemd.user.services ? "mycroft-server-${viki.id}")
    && caseyUnit.wantedBy == [ "multi-user.target" ]
    && caseyUnit.wants == [ "network-online.target" ]
    && builtins.elem "network-online.target" caseyUnit.after
    && builtins.elem "moot-wright-config-${casey.name}.service" caseyUnit.after
    && builtins.elem "t3-${casey.name}.service" caseyUnit.after
    && caseyUnit.unitConfig.RequiresMountsFor == [ "/home/${casey.name}" ]
    &&
      caseyUnit.restartTriggers == [ mycroftCfg.environment.etc."moot-wright/${casey.name}.env".source ]
    && caseyUnit.serviceConfig.User == casey.name
    && caseyUnit.serviceConfig.Group == casey.name
    && caseyUnit.serviceConfig.WorkingDirectory == "/home/${casey.name}"
    && caseyUnit.serviceConfig.EnvironmentFile == "/etc/moot-wright/${casey.name}.env"
    && caseyUnit.serviceConfig.RuntimeDirectory == "mycroft-server-${casey.id}"
    && caseyUnit.serviceConfig.RuntimeDirectoryMode == "0700"
    && caseyUnit.serviceConfig.ExecStart == lib.getExe mycroftPkgs.mycroft-server
    && caseyUnit.environment.MYCROFT_SOCKET == "/run/mycroft-server-${casey.id}/phone.sock"
    && caseyUnit.environment.MYCROFT_STATE_DIR == "/home/${casey.name}/.local/state/mycroft-server"
    &&
      caseyUnit.environment.MYCROFT_PHONE_TOKEN_FILE
      == "/home/${casey.name}/.local/state/mycroft-server/phone-token"
    &&
      caseyUnit.environment.MYCROFT_MAIN_THREAD_FILE
      == "/home/${casey.name}/mycroft/${casey.id}/main-thread"
    && caseyUnit.environment.MYCROFT_AGENT_MCP_PORT == toString casey.phoneMcpPort
    && caseyUnit.environment.MYCROFT_AGENT_NAME == "Mycroft"
    && caseyUnit.environment.MYCROFT_PUBLIC_URL == caseyUrl
    && caseyUnit.environment.MYCROFT_PUSH_SUBJECT == caseyUrl
    && caseyUnit.environment.MYCROFT_T3_URL == "http://${network.guestAddress}:${toString casey.t3Port}"
    && lib.hasSuffix "/bin/t3" caseyUnit.environment.MYCROFT_T3_BIN
    && caseyUnit.environment.MYCROFT_TITLES_URL == "https://moot-llm.example.ts.net"
    && caseyUnit.environment.MISTRAL_API_KEY == "TS_EGRESS_PLACEHOLDER_MISTRAL_API_KEY"
    && caseyUnit.environment.MYCROFT_STT_PROVIDERS == "mistral"
    && caseyUnit.environment.MYCROFT_STT_CA_BUNDLE_FILE == "/etc/ssl/certs/ca-certificates.crt"
    && builtins.elem ../config/ts-egress-ca.pem mycroftCfg.security.pki.certificateFiles
    && lib.hasInfix "-Dhttps.proxyHost=${network.hostAddress}" caseyUnit.environment.JAVA_TOOL_OPTIONS
    && lib.hasInfix "-Dhttps.proxyPort=${toString casey.proxyPort}" caseyUnit.environment.JAVA_TOOL_OPTIONS
    && lib.hasInfix "-Dhttp.nonProxyHosts=localhost|127.0.0.1|::1|${network.guestAddress}" caseyUnit.environment.JAVA_TOOL_OPTIONS
    &&
      lib.hasInfix "T3CODE_HOME=${lib.escapeShellArg "/home/${casey.name}/.t3"}\n"
        mycroftCfg.environment.etc."moot-wright/${casey.name}.env".text
    &&
      lib.hasInfix "SSL_CERT_FILE=/etc/ssl/certs/ca-certificates.crt\n"
        mycroftCfg.environment.etc."moot-wright/${casey.name}.env".text
    && !(lib.hasInfix "MISTRAL_API_KEY" mycroftCfg.environment.etc."moot-wright/${casey.name}.env".text)
    && !(lib.hasInfix "MYCROFT_STT_" mycroftCfg.environment.etc."moot-wright/${casey.name}.env".text)
    && !(lib.hasInfix "MISTRAL_API_KEY" mycroftCfg.environment.extraInit)
    && !(lib.hasInfix "MYCROFT_STT_" mycroftCfg.environment.extraInit)
    && !(mycroftCfg.systemd.services."t3-${casey.name}".environment ? MISTRAL_API_KEY)
    && !(mycroftCfg.systemd.services."t3-${casey.name}".environment ? MYCROFT_STT_PROVIDERS)
    && !(mycroftCfg.systemd.services."t3-${casey.name}".environment ? MYCROFT_STT_CA_BUNDLE_FILE)
    && !(mycroftCfg.systemd.services."phone-splitter-${casey.id}".environment ? MISTRAL_API_KEY)
    && !(mycroftCfg.systemd.services."phone-splitter-${casey.id}".environment ? MYCROFT_STT_PROVIDERS)
    && !(mycroftCfg.systemd.user.services.mycroft-sync.environment ? MISTRAL_API_KEY)
    && !(mycroftCfg.systemd.user.services.mycroft-sync.environment ? MYCROFT_STT_PROVIDERS)
    && !(mycroftCfg.systemd.services."t3-${viki.name}".environment ? MISTRAL_API_KEY)
    && !(mycroftCfg.systemd.services."t3-${name}".environment ? MISTRAL_API_KEY)
    && !(lib.hasInfix "MYCROFT_PHONE_TOKEN_FILE"
      mycroftCfg.environment.etc."moot-wright/${viki.name}.env".text
    )
    && !(lib.hasInfix "MYCROFT_PUBLIC_URL"
      mycroftCfg.environment.etc."moot-wright/${viki.name}.env".text
    )
    && !(lib.hasInfix "MYCROFT_STATE_DIR"
      mycroftCfg.environment.etc."moot-wright/${viki.name}.env".text
    )
    &&
      lib.hasInfix
        "MYCROFT_STATE_DIR=${lib.escapeShellArg "/home/${casey.name}/.local/state/mycroft-server"}\n"
        mycroftCfg.environment.etc."moot-wright/${casey.name}.env".text
    && lib.elem mycroftPkgs.mycroft-server mycroftCfg.users.users.${casey.name}.packages
    && lib.hasInfix (builtins.unsafeDiscardStringContext (toString expectedCaseyClaudeState)) (
      builtins.unsafeDiscardStringContext
        mycroftCfg.systemd.services."moot-wright-config-${casey.name}".serviceConfig.ExecStart.text
    )
    &&
      mycroftCfg.modules.microvm-guest.mootVm.network.ingressPorts == [
        3780
        casey.splitterPort
        viki.t3Port
      ]
    && lib.hasInfix "${toString casey.splitterPort}, ${toString casey.phoneMcpPort}" mycroftCfg.networking.nftables.tables.moot-wright-members.content
  )
  "a phone member gets the /mycroft/* splitter with 50MiB cap, mycroft-server unit and mycroft-mcp registration while a non-phone member gets none";
assert lib.assertMsg (
  let
    c = cfg;
    uninstructed =
      (guest.extendModules {
        modules = [
          {
            modules.microvm-guest.mootWright.instructions = {
              extraText = lib.mkForce "";
              extraFiles = lib.mkForce [ ];
              antigravity.extraFiles = lib.mkForce [ ];
            };
          }
        ];
      }).config;
    t3Path = config: user: config.systemd.services."t3-${user}".path;
  in
  writesInstructions (configureText c "moot-wright-config")
  && !(lib.elem antigravityCli (t3Path c name))
  && lib.all (
    m:
    !(writesInstructions (configureText c "moot-wright-config-${m.name}"))
    && lib.elem antigravityCli (t3Path c m.name)
  ) members
  && !(writesInstructions (configureText uninstructed "moot-wright-config"))
  && lib.elem antigravityCli (t3Path uninstructed name)
  && lib.all (
    m: !(writesInstructions (configureText homestead.config "moot-wright-config-${m.name}"))
  ) homesteadMembers
) "only the base wright of a stead with instructions writes them and wraps agy";
pkgs.testers.runNixOSTest {
  name = "moot-wright";
  node.specialArgs = { inherit inputs; };

  nodes.lan = {
    networking.firewall.enable = false;
    networking.interfaces.eth1.ipv4 = {
      addresses = [
        {
          address = "198.51.100.10";
          prefixLength = 24;
        }
      ];
      routes = [
        {
          address = "10.77.0.0";
          prefixLength = 30;
          via = "192.168.1.1";
        }
      ];
    };
    systemd.services.peer-echo = {
      wantedBy = [ "multi-user.target" ];
      script = ''exec ${lib.getExe pkgs.socat} TCP-LISTEN:80,fork,reuseaddr SYSTEM:'echo "peer=$SOCAT_PEERADDR"' '';
    };
    systemd.services.udp-sink = {
      wantedBy = [ "multi-user.target" ];
      script = "exec ${lib.getExe pkgs.socat} -u UDP-RECV:9999,reuseaddr OPEN:/run/udp-sink,creat,append";
    };
    systemd.services.wg-sink = {
      wantedBy = [ "multi-user.target" ];
      script = "exec ${lib.getExe pkgs.socat} -u UDP-RECV:41641,reuseaddr OPEN:/run/wg-sink,creat,append";
    };
    systemd.services.other-port-sink = {
      wantedBy = [ "multi-user.target" ];
      script = "exec ${lib.getExe pkgs.socat} -u UDP-RECV:41643,reuseaddr OPEN:/run/wg-sink,creat,append";
    };
    systemd.services.dns-sink = {
      wantedBy = [ "multi-user.target" ];
      script = "exec ${lib.getExe pkgs.socat} -u UDP-RECV:53,reuseaddr OPEN:/run/dns-sink,creat,append";
    };
    environment.systemPackages = [ pkgs.socat ];
  };

  nodes.host = {
    imports = [
      inputs.microvm.nixosModules.host
      inputs.impermanence.nixosModules.impermanence
      ../modules/motd.nix
      ../modules/microvm-host
    ];
    environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
    modules.microvm-host = {
      enable = true;
      baseZfsDataset = "tank/microvms";
      mootNodeUplinks = [ "eth1" ];
      mootNodePeers = [
        {
          address = "192.168.1.2";
          port = 41641;
        }
      ];
      mootNodes.${name} = record;
    };
    microvm.vms.${name} = {
      evaluatedConfig = guest;
      autostart = false;
    };
    environment.etc."members-only.env".text = envFile membersOnlyHost;
    networking.interfaces.eth1.ipv4.routes = [
      {
        address = "198.51.100.0";
        prefixLength = 24;
        via = "192.168.1.2";
      }
    ];
    boot.supportedFilesystems = [ "zfs" ];
    networking.hostId = "8425e349";
    networking.useNetworkd = true;
    systemd.services.host-echo = {
      wantedBy = [ "multi-user.target" ];
      script = "exec ${lib.getExe pkgs.socat} TCP-LISTEN:8080,fork,reuseaddr SYSTEM:'echo host'";
    };
    environment.systemPackages = [
      pkgs.socat
      pkgs.curl
      pkgs.tailscale
    ];
    virtualisation = {
      cores = 6;
      memorySize = 6144;
      emptyDiskImages = [ 8192 ];
      qemu.options = [
        "-cpu"
        "host"
      ];
      additionalPaths = [
        cfg.microvm.deploy.sshSwitch
        movedGuest.config.microvm.deploy.sshSwitch
        mycroftUnchangedGuest.config.microvm.deploy.sshSwitch
        mycroftUpgradedGuest.config.microvm.deploy.sshSwitch
      ];
    };
    users.users.casey = {
      isNormalUser = true;
      password = "TS_EGRESS_PLACEHOLDER_MAIL_CASEY";
    };
    users.users.mycroft = {
      isNormalUser = true;
      password = "TS_EGRESS_PLACEHOLDER_MAIL_CASEY_MYCROFT";
    };
    services.dovecot2 = {
      enable = true;
      enablePAM = true;
      settings = {
        dovecot_config_version = pkgs.dovecot.version;
        dovecot_storage_version = pkgs.dovecot.version;
        protocols.imap = true;
        mail_driver = "maildir";
        mail_path = "~/Maildir";
        auth_username_format = "%{user | username}";
        ssl = "required";
        ssl_server_cert_file = "${mailPki}/imap.pem";
        ssl_server_key_file = "${mailPki}/imap.key";
        "namespace inbox" = {
          inbox = true;
          "mailbox Sent" = {
            special_use = "\\Sent";
            auto = "subscribe";
          };
        };
      };
    };
    systemd.services.dovecot = {
      wantedBy = lib.mkForce [ ];
      serviceConfig.NetworkNamespacePath = "/run/netns/${netns}";
    };
    environment.etc."microvm-test-key" = {
      source = sshKeys.snakeOilEd25519PrivateKey;
      mode = "0600";
    };
    programs.ssh.extraConfig = ''
      Host vsock-mux/*
        User root
        IdentityFile /etc/microvm-test-key
        BatchMode yes
        StrictHostKeyChecking no
        UserKnownHostsFile /dev/null
        ControlMaster auto
        ControlPath /run/ssh-mux-%C
        ControlPersist 120
    '';
  };

  testScript = ''
    import base64
    import json
    import shlex
    import tomllib

    name = "${name}"
    uid = 2001
    netns = "${netns}"
    state = f"/var/lib/microvms/{name}"
    target = f"root@vsock-mux/{state}/notify.vsock"
    ssh = f"ssh -n {target}"
    authkey = "tskey-auth-moot-wright-test-0b5e"
    home = f"/home/{name}"
    tap = "${network.tapId}"
    tap_host = "${network.hostAddress}"
    guest_addr = "${network.guestAddress}"
    spoofed = "192.168.1.77"
    node = f"moot-node@{name}.service"
    peer = "192.168.1.2"
    node_addr = "${record.uplink.nodeAddress}"
    endpoint = "${record.endpoint.address}:${toString record.endpoint.port}"
    localapi = f"/var/lib/private/moot-nodes/{name}/localapi.sock"
    in_node = f"ip netns exec {netns}"
    as_wright = f"setpriv --reuid={uid} --regid={uid} --init-groups"
    members = json.loads('${builtins.toJSON members}')
    member_key = {m["id"]: f"tskey-auth-moot-member-{m['id']}-test" for m in members}


    def as_user(uid):
        return f"setpriv --reuid={uid} --regid={uid} --init-groups"


    def member_unit(m):
        return f"moot-node@{name}-{m['id']}.service"


    def ingress(m):
        return m["splitterPort"] if m["phone"] else m["t3Port"]
    targets = {
        "internet": ("198.51.100.10", 80),
        "lan": ("192.168.1.2", 80),
        "host on the lan": ("192.168.1.1", 8080),
        "node tap address": (tap_host, 8080),
        "tailnet": ("100.100.100.100", 80),
    }


    def guest(cmd):
        return host.succeed(f"{ssh} {shlex.quote(cmd)}")


    def guest_fail(cmd):
        host.fail(f"{ssh} {shlex.quote(cmd)}")


    def guest_all_fail(cmds):
        lines = ["set -u", "pids=()"]
        for c in cmds:
            lines.append(f"( {c} ) >/dev/null 2>&1 & pids+=($!)")
        lines.append("for p in \"''${pids[@]}\"; do if wait \"$p\"; then exit 1; fi; done")
        guest("\n".join(lines))


    def as_login(user, cmd):
        return f"runuser -l {user} -c {shlex.quote(cmd)}"


    def wright(cmd):
        return guest(as_login(name, cmd))


    def tcp(addr, port, opts=""):
        return f"socat -T1 - TCP:{addr}:{port},connect-timeout=1{opts} </dev/null"


    def udp(tag, addr, port, opts=""):
        return f"echo {tag} | socat -u - UDP:{addr}:{port}{opts}"


    def write_json(path, value):
        data = base64.b64encode(json.dumps(value).encode()).decode()
        wright(f"echo {data} | base64 -d > {path}")


    def main_pid(unit):
        return guest(f"systemctl show -P MainPID {unit}").strip()


    def host_pid(unit):
        return host.succeed(f"systemctl show -P MainPID {unit}").strip()


    def check_base_node():
        host.wait_until_succeeds(f"{in_node} ss -Hulnp | grep ':41642 ' | grep -q ts-plug")
        host.wait_until_succeeds(f"test -S {localapi}")
        status = json.loads(host.succeed(f"tailscale --socket {localapi} status --json"))
        assert "BackendState" in status, status


    def node_drops():
        rules = json.loads(host.succeed(f"{in_node} nft -j list chain inet moot-node prerouting"))["nftables"]
        exprs = [r["rule"]["expr"] for r in rules if "rule" in r]
        return sum(e["counter"]["packets"] for expr in exprs if any("drop" in e for e in expr) for e in expr if "counter" in e)


    def member_rejects(m):
        rules = json.loads(guest(f"nft -j list chain inet moot-wright-members {m['name']}"))["nftables"]
        return sum(e["counter"]["packets"] for r in rules if "rule" in r for e in r["rule"]["expr"] if "counter" in e)


    def peer_accepts():
        rules = json.loads(host.succeed("nft -j list chain inet moot-nodes forward"))["nftables"]
        exprs = [r["rule"]["expr"] for r in rules if "rule" in r and "@moot-peers" in json.dumps(r)]
        assert exprs, "no rule matches @moot-peers"
        return sum(e["counter"]["packets"] for expr in exprs for e in expr if "counter" in e)


    lan.start()
    host.start()
    lan.wait_for_unit("peer-echo.service")
    lan.wait_for_unit("udp-sink.service")
    lan.wait_for_unit("dns-sink.service")
    lan.wait_for_unit("wg-sink.service")
    lan.wait_for_unit("other-port-sink.service")
    host.wait_for_unit("multi-user.target")
    # As on the real hosts: virtiofs checks a non-root guest user against POSIX ACLs.
    host.succeed("zpool create -O mountpoint=none -O acltype=posixacl -O xattr=sa tank /dev/vdb")
    host.succeed(
        "install -d -m 0700 /run/keys"
        f" && printf %s {authkey} > /run/keys/{name}-ts-authkey"
        f" && chmod 0400 /run/keys/{name}-ts-authkey"
    )
    for m in members:
        host.succeed(f"printf %s {member_key[m['id']]} > /run/keys/{m['name']}-ts-authkey && chmod 0400 /run/keys/{m['name']}-ts-authkey")
    host.succeed(f"systemctl start microvm@{name}.service")
    host.wait_until_succeeds(f"{ssh} true", timeout=600)
    host.wait_for_unit(node)
    guest("systemctl is-system-running --wait || true")
    boot_id = guest("cat /proc/sys/kernel/random/boot_id").strip()

    with subtest("the VM's tap and its node live only in the node's namespace"):
        host.fail(f"ip link show {tap}")
        host.succeed(f"{in_node} ip -4 addr show {tap} | grep -q '{tap_host}/30'")
        for unit in [f"microvm@{name}.service", node]:
            assert host.succeed(f"ip netns identify {host_pid(unit)}").strip() == netns, unit
        guest(f"ip -4 addr show uplink | grep -q '{guest_addr}/30'")
        guest("! ss -Htln | grep -q ':22 '")
        guest("test -s /var/lib/ssh/ssh_host_ed25519_key")
        guest("findmnt -n -o FSTYPE /nix/.rw-store | grep -qx ext4")

    with subtest("the guest holds no tailnet key and no node state"):
        guest("! pgrep -x ts-plug")
        guest(f"! getent passwd ts-{name}")
        guest("! ls /var/lib | grep -q ts-plug")
        guest("! test -e /run/host-secrets/ts-authkey")
        # grep exits 1 only when it read everything and matched nothing.
        guest(f"rc=0; grep -rlFs -D skip -e {authkey} /etc /var /home /run || rc=$?; test $rc -eq 1")
        environ = host.succeed(f"tr '\\0' '\\n' < /proc/{host_pid(node)}/environ")
        assert f"TS_AUTHKEY={authkey}" in environ.splitlines(), "the node did not get its auth key"
        cmdline = host.succeed(f"tr '\\0' ' ' < /proc/{host_pid(node)}/cmdline")
        for want in [
            f"-hostname {name} ",
            f"-https-port 443:{guest_addr}:3780 ",
            f"-http-proxy {tap_host}:1056 ",
            "-exit-node ward ",
            "-dns-resolver 198.51.100.10:53 ",
            "-transparent-tcp 127.0.0.1:15001 ",
            "-transparent-udp 127.0.0.1:15001 ",
            "-port 41642 ",
            f"-static-endpoint {endpoint} ",
            f"-localapi-socket /var/lib/moot-nodes/{name}/localapi.sock ",
            "-advertise-tags tag:moot-wright",
        ]:
            assert want in cmdline, f"{want}: {cmdline}"
        assert "-no-default-https" not in cmdline, cmdline
        host.succeed(f"test -d /var/lib/private/moot-nodes/{name}")

    with subtest("the node listens on its fixed port and answers on its LocalAPI socket"):
        check_base_node()

    with subtest("T3 answers the node's inbound path and nothing else"):
        guest(f"systemctl start moot-wright-config.service t3-{name}.service")
        guest(f"systemctl is-active t3-{name}.service user@{uid}.service")
        # The node's -https-port 443:<guest>:3780 reverse proxy dials this
        # address from the node's namespace. Without a control server the
        # node cannot log in, so a client in that namespace stands in for it.
        host.wait_until_succeeds(
            f"{in_node} curl -s -o /dev/null -w '%{{http_code}}' http://{guest_addr}:3780/ | grep -qv '^000$'",
            timeout=300,
        )
        guest(f"ss -Htln | grep -q '{guest_addr}:3780'")
        # The login environment sends other HTTP through the node's proxy, where
        # nothing listens yet, so any status from T3 shows the guest address
        # bypasses it.
        assert wright(f"curl -s -o /dev/null -w '%{{http_code}}' http://{guest_addr}:3780/").strip() != "000"
        host.fail(f"curl -s --connect-timeout 1 http://{guest_addr}:3780/")
        lan.fail(f"socat -T1 - TCP:{guest_addr}:3780,connect-timeout=1 </dev/null")

    with subtest("nix-daemon builds locally and fetches through the node's proxy"):
        guest("NIX_REMOTE=daemon nix-store -q --hash /run/current-system")
        wright("NIX_REMOTE=daemon nix-store -q --hash /run/current-system")
        environ = guest(f"tr '\\0' '\\n' < /proc/{main_pid('nix-daemon')}/environ")
        assert f"HTTPS_PROXY=http://{tap_host}:1056" in environ, environ
        conf = guest("cat /etc/nix/nix.conf")
        assert "max-jobs = 2" in conf, conf
        assert "extra-substituters = https://moot-cache.example.ts.net" in conf, conf
        guest("! test -s /etc/nix/machines")
        drv = 'derivation { name = "moot-local"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo built > $out" ]; }'
        out = guest(f"NIX_REMOTE=daemon nix-build --no-out-link --option substitute false -E {shlex.quote(drv)}").strip()
        assert guest(f"cat {out}").strip() == "built"
        out = wright(f"NIX_REMOTE=daemon nix-build --no-out-link --option substitute false -E {shlex.quote(drv.replace('moot-local', 'moot-local-wright'))}").strip()
        assert guest(f"cat {out}").strip() == "built"

    with subtest("members may not use the nix-daemon"):
        for m in members:
            user = m["name"]
            drv_m = shlex.quote(drv.replace("moot-local", f"moot-local-{m['id']}"))
            guest_fail(as_login(user, "NIX_REMOTE=daemon nix-store -q --hash /run/current-system"))
            guest_fail(as_login(user, f"NIX_REMOTE=daemon nix-build --no-out-link --option substitute false -E {drv_m}"))
            guest(f"journalctl -u nix-daemon.service --no-pager | grep -qF \"'{user}' is not allowed to connect\"")

    with subtest("with the node stopped, nothing leaves the VM"):
        host.succeed(f"systemctl stop {node}")
        host.succeed(f"systemctl is-active microvm@{name}.service moot-node-netns@{name}.service")
        guest(f"ip addr add {spoofed}/32 dev uplink")
        guest("sysctl -qw net.ipv6.conf.uplink.disable_ipv6=0 && ip -6 addr add fd00::2/64 dev uplink nodad && ip -6 route add default dev uplink")
        before = node_drops()
        probes = []
        for addr, port in targets.values():
            probes.extend([
                tcp(addr, port),
                f"{as_wright} {tcp(addr, port)}",
                tcp(addr, port, f",bind={spoofed}"),
            ])
        for addr in ["198.51.100.10", "192.168.1.1", tap_host]:
            probes.append(f"ping -c1 -W1 {addr}")
        probes.append("socat -T1 - 'TCP6:[2001:db8::10]:80,connect-timeout=1' </dev/null")
        guest_all_fail(probes)
        guest("\n".join([
            udp("leak-root", "198.51.100.10", 9999),
            f"{as_wright} {udp('leak-wright', '198.51.100.10', 9999)}",
            udp("leak-spoofed", "198.51.100.10", 9999, f",bind={spoofed}"),
            udp("leak-peer", peer, 41641),
            f"{as_wright} {udp('leak-peer-wright', peer, 41641)}",
            udp("leak-peer-spoofed", peer, 41641, f",bind={spoofed}"),
            "echo leak-v6 | socat -u - 'UDP6:[2001:db8::10]:9999' || true",
            "timeout 3 getent hosts leak-dns.example || true",
        ]))
        lan.succeed("sleep 1; ! grep -aqs leak /run/udp-sink /run/dns-sink /run/wg-sink")
        assert node_drops() > before, "the node's namespace dropped nothing"

    with subtest("the node's own WireGuard reaches only listed LAN peers, and they reach it"):
        before = peer_accepts()
        host.succeed(f"echo node-wg | {in_node} socat -u - UDP:{peer}:41641,sourceport=41642")
        host.succeed(f"echo node-other-port | {in_node} socat -u - UDP:{peer}:41643")
        host.fail(f"{in_node} {tcp(peer, 80)}")
        lan.wait_until_succeeds("grep -aq node-wg /run/wg-sink", timeout=30)
        lan.succeed("sleep 2; ! grep -aq node-other-port /run/wg-sink")
        assert peer_accepts() > before, "the peer rule accepted nothing"
        host.succeed(f"systemd-run --unit=node-wg {in_node} ${lib.getExe pkgs.socat} UDP-LISTEN:41642,bind={node_addr},reuseaddr,fork SYSTEM:'echo node'")
        host.succeed("sleep 1")
        assert lan.succeed(f"echo peer | socat -T3 - UDP:{endpoint}").strip() == "node"
        lan.succeed("ip addr add 192.168.1.50/24 dev eth1")
        _, stranger = lan.execute(f"echo stranger | socat -T3 - UDP:{endpoint},bind=192.168.1.50")
        assert stranger.strip() != "node", "an unlisted LAN host reached the node"
        lan.succeed("ip addr del 192.168.1.50/24 dev eth1")
        host.succeed("systemctl stop node-wg")

    with subtest("every guest flow arrives at the node's capture and nowhere else"):
        # The node cannot log in without a control server, so it never opens
        # its listeners; probes on the same addresses stand in for them.
        host.succeed(f"systemd-run --unit=capture-tcp {in_node} ${lib.getExe pkgs.socat} TCP-LISTEN:15001,bind=127.0.0.1,ip-transparent,reuseaddr,fork SYSTEM:'echo captured'")
        host.succeed(f"systemd-run --unit=capture-udp {in_node} ${lib.getExe pkgs.socat} -u UDP-RECV:15001,bind=127.0.0.1,ip-transparent,reuseaddr OPEN:/run/captured-udp,creat,append")
        host.succeed(f"systemd-run --unit=proxy-probe {in_node} ${lib.getExe pkgs.socat} TCP-LISTEN:1056,bind={tap_host},reuseaddr,fork SYSTEM:'echo proxy'")
        host.succeed("sleep 1")
        for label, (addr, port) in targets.items():
            assert guest(tcp(addr, port)).strip() == "captured", label
        guest_all_fail([tcp(addr, port, f",bind={spoofed}") for addr, port in targets.values()])
        assert guest(tcp(tap_host, 1056)).strip() == "proxy"
        guest("\n".join([
            udp("captured-udp", "198.51.100.10", 9999),
            udp("spoofed-udp", "198.51.100.10", 9999, f",bind={spoofed}"),
            udp("captured-peer", peer, 41641),
            "timeout 2 getent hosts captured-dns.example || true",
        ]))
        host.wait_until_succeeds("grep -aq captured-udp /run/captured-udp && grep -aq captured-dns /run/captured-udp && grep -aq captured-peer /run/captured-udp")
        host.succeed("sleep 1; ! grep -aq spoofed /run/captured-udp")
        lan.succeed("! grep -aqs -e leak -e captured -e spoofed /run/udp-sink /run/dns-sink /run/wg-sink")
        host.succeed("systemctl stop capture-tcp capture-udp proxy-probe")
        guest(f"ip addr del {spoofed}/32 dev uplink && ip -6 addr del fd00::2/64 dev uplink")
        host.succeed(f"systemctl start {node}")

    with subtest("nothing outside the node reaches into the guest"):
        guest("systemd-run --unit=guest-echo socat TCP-LISTEN:7000,fork,reuseaddr SYSTEM:'echo guest'")
        guest("sleep 1; socat -T3 - TCP:127.0.0.1:7000 </dev/null | grep -qx guest")
        lan.fail(f"socat -T1 - TCP:{guest_addr}:7000,connect-timeout=1 </dev/null")
        host.fail(f"socat -T1 - TCP:{guest_addr}:7000,connect-timeout=1 </dev/null")

    with subtest("the wright cannot notify the host's microvm unit over VSOCK"):
        for prefix in [as_wright, ""]:
            guest(f"printf STATUS=leak | timeout 5 {prefix} socat -u - VSOCK-CONNECT:2:8888 || true")
        host.succeed("sleep 2")
        host.fail(f"test -e {state}/notify.vsock_8888")
        host.fail("ss -Hxl | grep -F notify.vsock_8888")
        status = host.succeed(f"systemctl show -P StatusText microvm@{name}.service")
        assert "leak" not in status, status

    with subtest("no CLIProxyAPI key in the guest"):
        guest("! test -e /run/host-secrets")
        guest("! test -e /run/moot-wright")
        t3_env = guest(f"tr '\\0' '\\n' < /proc/{main_pid('t3-' + name)}/environ")
        assert "TS_EGRESS_PLACEHOLDER_GITHUB_TOKEN" in t3_env, t3_env
        variables = dict(line.split("=", 1) for line in t3_env.splitlines() if "=" in line)
        assert variables["GH_TOKEN"] == "TS_EGRESS_PLACEHOLDER_BRK_ABCDEFG2"
        assert f"HTTPS_PROXY=http://{tap_host}:1056" in t3_env, t3_env
        assert f"NO_PROXY=localhost,127.0.0.1,::1,{guest_addr}" in t3_env, t3_env
        trace = wright("strace -f -qq -v -s 512 -e trace=execve codex --version 2>&1")
        assert "CLIPROXY_API_KEY=tailnet" in trace, trace
        trace = wright("strace -f -qq -v -s 512 -e trace=execve claude --version 2>&1")
        assert "ANTHROPIC_AUTH_TOKEN=tailnet" in trace, trace
        assert "ANTHROPIC_BASE_URL=https://moot-llm.example.ts.net" in trace, trace
        for d in ["pi", "pi-t3"]:
            models = json.loads(guest(f"cat {home}/.config/{d}/agent/models.json"))
            cliproxy = models["providers"]["cliproxy"]
            assert cliproxy["baseUrl"] == "https://moot-llm.example.ts.net", cliproxy["baseUrl"]
            assert cliproxy["apiKey"] == "tailnet", cliproxy["apiKey"]

    with subtest("no secret reaches a managed config"):
        # grep exits 1 only when it read everything and matched nothing.
        guest(f"rc=0; grep -rlFs -e {authkey} /etc {home}/.config {home}/.t3 || rc=$?; test $rc -eq 1")

    with subtest("all four providers, T3 and harness-plugins-sync are configured"):
        for tool in ["claude", "codex", "pi", "agy", "t3", "harness-plugins-sync"]:
            wright(f"command -v {tool}")
        wright("! command -v bb")
        wright("! systemctl --user is-active mycroft-sync.timer")
        for tool in ["claude", "codex", "pi"]:
            wright(f"timeout 120 {tool} --version")
        settings = json.loads(guest(f"cat {home}/.t3/userdata/settings.json"))
        assert settings["linkedEnvironmentsEnabled"] is True
        assert "environmentName" not in settings, settings
        assert sorted(settings["providerInstances"]) == ["antigravity", "claudeAgent", "codex", "pi"], settings
        agy = settings["providerInstances"]["antigravity"]["config"]["binaryPath"]
        guest(f"test -x {agy}")
        codex = guest(f"cat {home}/.config/codex/config.toml")
        assert tomllib.loads(codex)["model"] == "gpt-6-luna", codex
        for d in ["pi", "pi-t3"]:
            assert json.loads(guest(f"cat {home}/.config/{d}/agent/settings.json"))["defaultModel"] == "gpt-6.2-sol"
        for want in ['model_provider = "cliproxy"', 'base_url = "https://moot-llm.example.ts.net/v1"', 'wire_api = "responses"', 'env_key = "CLIPROXY_API_KEY"']:
            assert want in codex, codex
        claude = json.loads(guest(f"cat {home}/.config/claude/settings.json"))
        assert claude["env"]["ANTHROPIC_BASE_URL"] == "https://moot-llm.example.ts.net", claude
        edn = guest(f"cat {home}/.config/ol-plugins-sync/config.edn")
        for want in [":discover-t3 true", ":peers []", '"harness-plugins" {:url']:
            assert want in edn, edn
        wright("systemctl --user is-active harness-plugins-sync.timer")
        timer = dict(
            line.split("=", 1)
            for line in wright(
                "systemctl --user show -p SubState -p Persistent -p TimersCalendar -p NextElapseUSecRealtime harness-plugins-sync.timer"
            ).splitlines()
            if "=" in line
        )
        assert timer["Persistent"] == "yes", timer
        assert "OnCalendar=*-*-* *:00/15:00" in timer.get("TimersCalendar", ""), timer
        assert timer["SubState"] in {"waiting", "running"}, timer
        if timer["SubState"] == "waiting":
            assert timer.get("NextElapseUSecRealtime"), timer

    with subtest("the base wright's harnesses get the global instructions, its members none"):
        expected = json.loads(${builtins.toJSON (builtins.toJSON expectedInstructions)})
        for path, text in expected.items():
            got = guest(f"cat {home}/{path}")
            assert got == text, (path, got)
            for m in members:
                guest(f"! test -e /home/{m['name']}/{path}")
        agents_md = "$GEMINI_HOME/config/AGENTS.md"
        run_agy = f"timeout 60 {agy} --version >/dev/null 2>&1 || true"
        linked = wright(f"export GEMINI_HOME=$(mktemp -d); {run_agy}; cat {agents_md}")
        assert linked == expected[".gemini/config/AGENTS.md"], linked
        relinked = wright(
            f"export GEMINI_HOME=$(mktemp -d); mkdir -p $GEMINI_HOME/config; "
            f"ln -s /nix/store/00000000000000000000000000000000-antigravity-AGENTS.md {agents_md}; "
            f"{run_agy}; readlink {agents_md}"
        ).strip()
        assert relinked.startswith("/nix/store/") and relinked.endswith("-antigravity-AGENTS.md"), relinked
        assert not relinked.startswith("/nix/store/0000"), relinked
        kept = wright(f"export GEMINI_HOME=$(mktemp -d); mkdir -p $GEMINI_HOME/config; echo mine > {agents_md}; {run_agy}; cat {agents_md}")
        assert kept == "mine\n", kept
        for m in members:
            m_agy = json.loads(guest(f"cat /home/{m['name']}/.t3/userdata/settings.json"))["providerInstances"]["antigravity"]["config"]["binaryPath"]
            guest(as_login(m["name"], f"export GEMINI_HOME=$(mktemp -d); timeout 60 {m_agy} --version >/dev/null 2>&1 || true; ! test -e {agents_md}"))

    with subtest("managed settings merge over the wright's own"):
        t3_path = f"{home}/.t3/userdata/settings.json"
        settings = json.loads(guest(f"cat {t3_path}"))
        mine_env = {"name": "MINE", "value": "1", "sensitive": False}
        settings["mine"] = 1
        instances = settings["providerInstances"]
        instances["custom"] = {}
        instances["codex"]["enabled"] = False
        instances["pi"].update(
            displayName="My Pi",
            enabled=False,
            environment=[{"name": "PI_CODING_AGENT_DIR", "value": "/stale", "sensitive": False}, mine_env],
        )
        instances["antigravity"]["config"]["binaryPath"] = "/nix/store/stale-agy"
        write_json(t3_path, settings)
        for d in ["pi", "pi-t3"]:
            write_json(f"{home}/.config/{d}/agent/settings.json", {"theme": "dark", "defaultModel": "mine/model", "packages": ["/stale"]})
            models = json.loads(guest(f"cat {home}/.config/{d}/agent/models.json"))
            models["providers"]["local"] = {"baseUrl": "http://127.0.0.1:8000"}
            models["providers"]["cliproxy"]["baseUrl"] = "https://stale"
            write_json(f"{home}/.config/{d}/agent/models.json", models)
        wright("printf '[projects.\"/x\"]\\ntrust_level = \"trusted\"\\n' >> ~/.config/codex/config.toml")
        guest("systemctl restart moot-wright-config.service")

        settings = json.loads(guest(f"cat {t3_path}"))
        instances = settings["providerInstances"]
        assert settings["mine"] == 1 and "custom" in instances, settings
        assert settings["linkedEnvironmentsEnabled"] is True
        assert instances["codex"]["enabled"] is False, instances
        pi_t3 = {"name": "PI_CODING_AGENT_DIR", "value": f"{home}/.config/pi-t3/agent", "sensitive": False}
        assert instances["pi"]["displayName"] == "My Pi" and instances["pi"]["enabled"] is False, instances
        assert instances["pi"]["environment"] == [mine_env, pi_t3], instances
        assert instances["antigravity"]["config"]["binaryPath"] == agy, instances
        for d, profile in [("pi", "pi-cli"), ("pi-t3", "pi")]:
            pi_settings = json.loads(guest(f"cat {home}/.config/{d}/agent/settings.json"))
            assert pi_settings["theme"] == "dark" and pi_settings["defaultModel"] == "mine/model", pi_settings
            profile_pkg, adapter = pi_settings["packages"]
            assert profile_pkg == f"{home}/.local/share/ol-plugins-sync/profiles/{profile}", pi_settings
            assert adapter.startswith("/nix/store/") and "-pi-mcp-adapter-" in adapter, pi_settings
            assert pi_settings["defaultProvider"] == "cliproxy", pi_settings
            providers = json.loads(guest(f"cat {home}/.config/{d}/agent/models.json"))["providers"]
            assert "local" in providers, providers
            assert providers["cliproxy"]["baseUrl"] == "https://moot-llm.example.ts.net", providers
        codex = guest(f"cat {home}/.config/codex/config.toml")
        assert "trust_level" in codex and 'model_provider = "cliproxy"' in codex, codex

    with subtest("the wright's identity"):
        assert wright("git config user.name").strip() == "${owner.name}"
        assert wright("git config user.email").strip() == "${owner.email}"
        assert wright("git config init.defaultBranch").strip() == "main"
        assert wright("echo $MOOT_MATRIX_ID").strip() == f"@{name}:moot.land"

    with subtest("LAN services resolve to their tailnet fronts"):
        for service, front in [("git", "moot-git"), ("src", "moot-src")]:
            url = wright(f"git ls-remote --get-url https://{service}.work.test/o/r.git").strip()
            assert url == f"https://{front}.example.ts.net/o/r.git", url
        read = "https://moot-src.example.ts.net/mcp/read"
        claude_mcp = json.loads(guest(f"cat {home}/.config/claude/.claude.json"))["mcpServers"]
        assert claude_mcp["code-search"] == {"type": "http", "url": read}, claude_mcp
        assert f'url = "{read}"' in guest(f"cat {home}/.config/codex/config.toml")
        for d in ["pi", "pi-t3"]:
            pi_mcp = json.loads(guest(f"cat {home}/.config/{d}/agent/mcp.json"))["mcpServers"]
            assert pi_mcp["code-search"]["url"] == read, pi_mcp
        assert "https://moot-git.example.ts.net/ramblurr/skills.git" in guest(f"cat {home}/.config/ol-plugins-sync/config.edn")

    hindsight_scripts = {"SessionStart": "sessionstart-hook", "UserPromptSubmit": "hook", "Stop": "stop-hook"}

    def hook_command(groups, event):
        [command] = [h["command"] for g in groups[event] for h in g["hooks"] if "-hindsight-" in h["command"] and not h["command"].endswith("\n")]
        return command

    with subtest("neither the base wright, root, nor any Codex has Hindsight hooks"):
        assert "hooks" not in json.loads(guest(f"cat {home}/.config/claude/settings.json")), "the base wright has Claude hooks"
        assert "hooks" not in tomllib.loads(guest(f"cat {home}/.config/codex/config.toml")), "the base wright has Codex hooks"
        guest("! test -e /etc/codex/config.toml")
        guest(f"! test -e {home}/.hindsight")
        guest("! test -e /root/.hindsight && ! grep -qs hindsight /root/.claude/settings.json /root/.config/claude/settings.json")
        assert "HINDSIGHT" not in wright("env"), "the base wright has Hindsight variables"

    with subtest("the base wright has neither the household server nor Codex code mode nor swamp"):
        assert "household" not in json.loads(guest(f"cat {home}/.config/claude/.claude.json"))["mcpServers"]
        for d in ["pi", "pi-t3"]:
            assert "household" not in json.loads(guest(f"cat {home}/.config/{d}/agent/mcp.json"))["mcpServers"]
        codex_config = tomllib.loads(guest(f"cat {home}/.config/codex/config.toml"))
        assert "household" not in codex_config["mcp_servers"], codex_config
        assert "code_mode" not in codex_config.get("features", {}), codex_config
        guest_fail(as_login(name, "command -v swamp"))
        guest_fail(as_login(name, "command -v shop"))
        base_login_env = wright("env")
        base_env_file = guest(f"cat /etc/moot-wright/{name}.env")
        for var in ["SWAMP_SERVE_URL", "SWAMP_API_KEY"]:
            assert var not in base_login_env, f"the base wright has {var}"
            assert var not in base_env_file, f"the base wright env file has {var}"

    with subtest("Home Assistant through moot-ha: MCP in every harness, REST URL, SSH key and route"):
        ha = "https://moot-ha.example.ts.net/api/webhook/mcp_workstead"
        claude_mcp = json.loads(guest(f"cat {home}/.config/claude/.claude.json"))["mcpServers"]
        assert claude_mcp["home-assistant"] == {"type": "http", "url": ha}, claude_mcp
        assert f'url = "{ha}"' in guest(f"cat {home}/.config/codex/config.toml")
        for d in ["pi", "pi-t3"]:
            pi_mcp = json.loads(guest(f"cat {home}/.config/{d}/agent/mcp.json"))["mcpServers"]
            assert pi_mcp["home-assistant"]["url"] == ha, pi_mcp
        assert wright("echo $HASS_SERVER").strip() == "https://moot-ha.example.ts.net"
        pub = wright("cat ~/.ssh/id_ed25519.pub")
        assert pub.startswith("ssh-ed25519 ") and pub.strip().endswith(f" {name}"), pub
        assert guest(f"stat -c '%U %a' {home}/.ssh/id_ed25519").strip() == f"{name} 600"
        guest("systemctl restart moot-wright-config.service")
        assert wright("cat ~/.ssh/id_ed25519.pub") == pub, "restarting the config replaced the key"
        hop = wright("ssh -G home.int.example.test")
        assert "user root" in hop and "proxycommand " in hop and "-T moot-ha.example.ts.net" in hop, hop
        front = wright("ssh -G moot-ha.example.ts.net")
        assert f"-X connect -x {tap_host}:1056 %h %p" in front, front
        known = guest("cat /etc/ssh/ssh_known_hosts")
        assert "moot-ha.example.ts.net" in known and "home.int.example.test" in known, known

    with subtest("each member node runs in the stead's namespace under its own identity"):
        for m in members:
            unit = member_unit(m)
            host.wait_for_unit(unit)
            pid = host_pid(unit)
            assert host.succeed(f"ip netns identify {pid}").strip() == netns, unit
            assert f"moot-node-netns@{name}.service" in host.succeed(f"systemctl show -P BindsTo {unit}"), unit
            environ = host.succeed(f"tr '\\0' '\\n' < /proc/{pid}/environ")
            assert f"TS_AUTHKEY={member_key[m['id']]}" in environ.splitlines(), "the member node did not get its own auth key"
            cmdline = host.succeed(f"tr '\\0' ' ' < /proc/{pid}/cmdline")
            for want in [
                f"-hostname {m['name']} ",
                f"-https-port 443:{guest_addr}:{ingress(m)} ",
                f"-http-proxy {tap_host}:{m['proxyPort']} ",
                "-exit-node ward ",
                "-dns-resolver 198.51.100.10:53 ",
                f"-localapi-socket /var/lib/moot-nodes/{name}-{m['id']}/localapi.sock ",
            ]:
                assert want in cmdline, f"{want}: {cmdline}"
            for unwanted in [" -transparent", " -port ", " -static-endpoint", " -advertise-tags", " -no-default-https"]:
                assert unwanted not in cmdline, f"{unwanted}: {cmdline}"
            host.succeed(f"test -d /var/lib/private/moot-nodes/{name}-{m['id']}")
            guest(f"rc=0; grep -rlFs -D skip -e {member_key[m['id']]} /etc /var /home /run || rc=$?; test $rc -eq 1")

    with subtest("each member's T3 runs as the member and answers its own node's inbound path"):
        for m in members:
            user, home_m = m["name"], f"/home/{m['name']}"
            guest(f"systemctl start moot-wright-config-{user}.service t3-{user}.service")
            guest(f"systemctl is-active t3-{user}.service user@{m['uid']}.service")
            assert guest(f"systemctl show -P User t3-{user}.service").strip() == user
            host.wait_until_succeeds(
                f"{in_node} curl -s -o /dev/null -w '%{{http_code}}' http://{guest_addr}:{ingress(m)}/ | grep -qv '^000$'",
                timeout=300,
            )
            assert guest(f"stat -c '%U %a' {home_m}").strip() == f"{user} 700"
            t3_env = guest(f"tr '\\0' '\\n' < /proc/{main_pid('t3-' + user)}/environ")
            assert f"HTTPS_PROXY=http://{tap_host}:{m['proxyPort']}" in t3_env, t3_env
            assert "HASS_SERVER" not in t3_env, t3_env
            assert f"NO_PROXY=localhost,127.0.0.1,::1,{guest_addr}" in t3_env, t3_env
            assert guest(as_login(user, f"curl -s -o /dev/null -w '%{{http_code}}' http://{guest_addr}:{m['t3Port']}/")).strip() != "000"
            guest(f"! test -e {home_m}/.ssh/id_ed25519")
            ha = f"https://moot-ha.example.ts.net/api/webhook/mcp_{name}"
            claude_mcp = json.loads(guest(f"cat {home_m}/.config/claude/.claude.json"))["mcpServers"]
            assert "code-search" in claude_mcp, claude_mcp
            assert claude_mcp["home-assistant"] == {"type": "http", "url": ha}, claude_mcp
            assert "household" not in claude_mcp, claude_mcp
            for d in ["pi", "pi-t3"]:
                pi_mcp = json.loads(guest(f"cat {home_m}/.config/{d}/agent/mcp.json"))["mcpServers"]
                assert pi_mcp["home-assistant"]["url"] == ha and "scope" not in pi_mcp["home-assistant"], pi_mcp
                assert "household" not in pi_mcp, pi_mcp
            codex_config = tomllib.loads(guest(f"cat {home_m}/.config/codex/config.toml"))
            assert codex_config["mcp_servers"]["home-assistant"] == {"url": ha}, codex_config
            assert "household" not in codex_config["mcp_servers"], codex_config
            assert codex_config["features"] == {"code_mode": True}, codex_config
            assert codex_config["model"] == "gpt-6.3-astra", codex_config
            for d in ["pi", "pi-t3"]:
                pi_settings = json.loads(guest(f"cat {home_m}/.config/{d}/agent/settings.json"))
                assert pi_settings["defaultModel"] == "gpt-6.3-astra", pi_settings
            claude_model = json.loads(guest(f"cat {home_m}/.config/claude/settings.json"))["model"]
            assert claude_model == "opus", claude_model
            groups = json.loads(guest(f"cat {home_m}/.config/claude/settings.json"))["hooks"]
            assert sorted(groups) == sorted(hindsight_scripts), groups
            for event, script in hindsight_scripts.items():
                hook = guest(f"cat {hook_command(groups, event)}")
                assert f"/dist/claude-{script}.js" in hook and f"{home_m}/mycroft/{m['id']}/main-thread" in hook, hook
            assert "hooks" not in codex_config, codex_config
            agent = json.loads(guest(f"cat {home_m}/.hindsight/coding-agent.json"))
            assert agent["bankId"] == m["bank"] == f"mycroft-{m['id']}", agent
            assert agent["apiUrl"] == "https://moot-hindsight.example.ts.net" and agent["apiToken"] == "tailnet", agent
            assert agent["autoInject"] == "recall" and agent["autoInjectEveryTurns"] == 1, agent
            assert agent["writeTools"] is False and agent["autoUpdate"] is False and agent["autoSeed"] is False, agent
            assert "HINDSIGHT" not in t3_env and "HINDSIGHT" not in guest(as_login(user, "env")), "member has Hindsight variables"
            guest(as_login(user, "command -v swamp"))
            assert guest(as_login(user, "swamp --version")).strip().startswith("swamp ")
            guest(as_login(user, "command -v shop"))
            assert guest(as_login(user, "shop --version")).strip().startswith("shop ")
            member_login_env = guest(as_login(user, "env"))
            member_env_file = guest(f"cat /etc/moot-wright/{user}.env")
            assert "MYCROFT_SOCKET=" not in t3_env and "MYCROFT_SOCKET=" not in member_env_file
            if m["phone"]:
                assert f"MYCROFT_SOCKET=/run/mycroft-server-{m['id']}/phone.sock" in member_login_env
                assert f"MYCROFT_STATE_DIR={home_m}/.local/state/mycroft-server" in member_login_env
                assert f"MYCROFT_PHONE_TOKEN_FILE={home_m}/.local/state/mycroft-server/phone-token" in member_login_env
            else:
                assert "MYCROFT_SOCKET=" not in member_login_env
                assert "MYCROFT_STATE_DIR=" not in member_login_env
            for env_text in [t3_env, member_login_env, member_env_file]:
                assert "MYCROFT_BACKGROUND_TASKS_FILE=" not in env_text
                assert "SWAMP_SERVE_URL=https://moot-swamp.example.ts.net" in env_text, env_text
                assert "SWAMP_API_KEY=TS_EGRESS_PLACEHOLDER_SWAMP_API_KEY" in env_text, env_text
                assert "DENO_CERT=/etc/ssl/certs/ca-certificates.crt" in env_text, env_text
            for unit in ["harness-plugins-sync.timer", "mycroft-sync.timer"]:
                guest(as_login(user, f"systemctl --user is-active {unit}"))
            guest(as_login(user, "command -v bb"))
            timer = guest(as_login(user, "systemctl --user show -p Persistent -p TimersCalendar mycroft-sync.timer"))
            assert "Persistent=yes" in timer and "OnCalendar=*-*-* *:00/5:00" in timer, timer
            env = guest(f"runuser -l {user} -c 'echo $HTTPS_PROXY $MOOT_MATRIX_ID'").split()
            assert env == [f"http://{tap_host}:{m['proxyPort']}", f"@{user}:moot.land"], env

    with subtest("plain su reaches the wright's user manager and still sees system units"):
        for user, user_uid in [(name, uid)] + [(m["name"], m["uid"]) for m in members]:
            runtime = f"/run/user/{user_uid}"
            check = (
                f'test "$XDG_RUNTIME_DIR" = {runtime} && '
                f'test "$DBUS_SESSION_BUS_ADDRESS" = unix:path={runtime}/bus && '
                "systemctl --user is-active harness-plugins-sync.timer && "
                f"systemctl is-active t3-{user}.service"
            )
            guest(f"su {user} -- -ic {shlex.quote(check)}")
            custom = 'test "$DBUS_SESSION_BUS_ADDRESS" = unix:path=/tmp/custom-bus'
            guest(f"DBUS_SESSION_BUS_ADDRESS=unix:path=/tmp/custom-bus su {user} -- -ic {shlex.quote(custom)}")

    with subtest("a member home still on the fleet Pi default moves to the member default; a picked model stays"):
        user, home_m = members[0]["name"], f"/home/{members[0]['name']}"
        old = {"defaultProvider": "cliproxy", "defaultModel": "gpt-6.2-sol", "theme": "dark"}
        for d, value in [("pi", old), ("pi-t3", {**old, "defaultModel": "gpt-6.2-astra"})]:
            data = base64.b64encode(json.dumps(value).encode()).decode()
            guest(as_login(user, f"rm {home_m}/.config/{d}/agent/.astra-default-applied"))
            guest(as_login(user, f"echo {data} | base64 -d > {home_m}/.config/{d}/agent/settings.json"))
        guest(f"systemctl restart moot-wright-config-{user}.service")
        cli = json.loads(guest(f"cat {home_m}/.config/pi/agent/settings.json"))
        t3_pi = json.loads(guest(f"cat {home_m}/.config/pi-t3/agent/settings.json"))
        assert cli["defaultModel"] == "gpt-6.3-astra" and cli["theme"] == "dark", cli
        assert t3_pi["defaultModel"] == "gpt-6.2-astra", t3_pi
        data = base64.b64encode(json.dumps(old).encode()).decode()
        guest(as_login(user, f"echo {data} | base64 -d > {home_m}/.config/pi/agent/settings.json"))
        guest(f"systemctl restart moot-wright-config-{user}.service")
        cli = json.loads(guest(f"cat {home_m}/.config/pi/agent/settings.json"))
        assert cli["defaultModel"] == "gpt-6.2-sol", cli

    with subtest("a member with the phone on reaches T3 and mycroft-server through its splitter; one without keeps the direct path"):
        assert [m["phone"] for m in members].count(True) == 1, members
        for m in members:
            user, home_m, uid_m = m["name"], f"/home/{m['name']}", m["uid"]
            as_member = lambda cmd: as_login(user, cmd)
            mcp = f"http://127.0.0.1:{m['phoneMcpPort']}/mcp"
            stale_phone = {"command": "${lib.getExe mycroftMcpStub}", "args": ["--port", str(m["phoneMcpPort"])]}
            claude_path = f"{home_m}/.config/claude/.claude.json"

            def member_write(path, text):
                guest(as_member(f"echo {base64.b64encode(text.encode()).decode()} | base64 -d > {path}"))

            if not m["phone"]:
                claude = json.loads(guest(f"cat {claude_path}"))
                claude.setdefault("mcpServers", {})["phone"] = {"type": "stdio", **stale_phone}
                claude["mcpServers"]["mycroft"] = {"type": "stdio", **stale_phone}
                member_write(claude_path, json.dumps(claude))
                member_write(f"{home_m}/.config/codex/config.toml", f'[mcp_servers.phone]\ncommand = {json.dumps(stale_phone["command"])}\nargs = {json.dumps(stale_phone["args"])}\n\n[mcp_servers.mycroft]\ncommand = {json.dumps(stale_phone["command"])}\nargs = {json.dumps(stale_phone["args"])}\n')
                for d in ["pi", "pi-t3"]:
                    pi_path = f"{home_m}/.config/{d}/agent/mcp.json"
                    pi = json.loads(guest(f"cat {pi_path}"))
                    pi.setdefault("mcpServers", {})["phone"] = dict(stale_phone)
                    pi["mcpServers"]["mycroft"] = dict(stale_phone)
                    member_write(pi_path, json.dumps(pi))
                guest(f"systemctl restart moot-wright-config-{user}.service")
            else:
                ha = f"https://moot-ha.example.ts.net/api/webhook/mcp_{name}"
                household = "https://moot-swamp.example.ts.net/mcp"
                claude = json.loads(guest(f"cat {claude_path}"))
                claude["mcpServers"]["phone"] = {"type": "stdio", **stale_phone}
                claude["mcpServers"]["mycroft"] = {"type": "http", "url": mcp}
                claude["mcpServers"]["household"] = {"type": "http", "url": household}
                member_write(claude_path, json.dumps(claude))
                member_write(f"{home_m}/.config/codex/config.toml", f'[mcp_servers.phone]\ncommand = {json.dumps(stale_phone["command"])}\nargs = {json.dumps(stale_phone["args"])}\n\n[mcp_servers.mycroft]\nurl = "{mcp}"\n\n[mcp_servers.home-assistant]\nurl = "{ha}"\nenabled = false\n\n[mcp_servers.household]\nurl = "{household}"\n')
                for d in ["pi", "pi-t3"]:
                    pi_path = f"{home_m}/.config/{d}/agent/mcp.json"
                    pi = json.loads(guest(f"cat {pi_path}"))
                    pi["mcpServers"]["phone"] = {**stale_phone, "description": "old"}
                    pi["mcpServers"]["mycroft"] = {"url": mcp, "description": "old"}
                    pi["mcpServers"]["home-assistant"]["disabled"] = True
                    pi["mcpServers"]["household"] = {"url": household}
                    member_write(pi_path, json.dumps(pi))
                for _ in range(2):
                    guest(f"systemctl restart moot-wright-config-{user}.service")
            claude_mcp = json.loads(guest(f"cat {home_m}/.config/claude/.claude.json"))["mcpServers"]
            codex_mcp = tomllib.loads(guest(f"cat {home_m}/.config/codex/config.toml"))["mcp_servers"]
            pi_mcps = [json.loads(guest(f"cat {home_m}/.config/{d}/agent/mcp.json"))["mcpServers"] for d in ["pi", "pi-t3"]]
            if not m["phone"]:
                for key in ["phone", "mycroft"]:
                    assert key not in claude_mcp and key not in codex_mcp, (claude_mcp, codex_mcp)
                    assert all(key not in pi for pi in pi_mcps), pi_mcps
                for unit in ["service", "socket"]:
                    guest_fail(f"systemctl cat phone-splitter-{m['id']}.{unit}")
                guest_fail(f"systemctl cat mycroft-server-{m['id']}.service")
                guest_fail(as_member(f"systemctl --user cat mycroft-server-{m['id']}.service"))
                for port in [m["splitterPort"], m["phoneMcpPort"]]:
                    guest(f"! ss -Htln | grep -q ':{port} '")
                continue

            mycroft_mcp = {"command": "${lib.getExe mycroftMcpStub}", "args": ["--port", str(m["phoneMcpPort"])]}
            assert claude_mcp["mycroft"] == {"type": "stdio", **mycroft_mcp}, claude_mcp
            assert "household" not in claude_mcp and "phone" not in claude_mcp, claude_mcp
            assert codex_mcp["mycroft"] == mycroft_mcp, codex_mcp
            assert codex_mcp["home-assistant"] == {"url": ha, "enabled": False}, codex_mcp
            assert "household" not in codex_mcp and "phone" not in codex_mcp, codex_mcp
            for pi in pi_mcps:
                assert {k: pi["mycroft"][k] for k in mycroft_mcp} == mycroft_mcp and "Mycroft" in pi["mycroft"]["description"], pi
                assert "url" not in pi["mycroft"] and pi["home-assistant"]["disabled"] is True, pi
                assert "household" not in pi and "phone" not in pi, pi
            guest("! ss -Htln | grep -q ':2019 '")

            splitter = f"http://{guest_addr}:{m['splitterPort']}"
            splitter_unit = f"phone-splitter-{m['id']}"
            mycroft_unit = f"mycroft-server-{m['id']}"
            mycroft_state = f"{home_m}/.local/state/mycroft-server"
            run_dir = f"/run/{mycroft_unit}"
            sock = f"{run_dir}/phone.sock"
            others = [as_user(o["uid"]) for o in members if o is not m] + [as_wright]

            def status(path):
                return host.succeed(f"{in_node} curl -s -o /dev/null -w '%{{http_code}}' {splitter}{path} || true").strip()

            guest(f"systemctl is-active {splitter_unit}.socket")
            guest_fail(as_member(f"systemctl --user cat {mycroft_unit}.service"))
            guest(f"systemctl is-active {mycroft_unit}.service")
            assert guest(f"systemctl show -P User {mycroft_unit}.service").strip() == user
            assert guest(f"systemctl show -P Group {mycroft_unit}.service").strip() == user
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            guest(f"timeout 60 sh -c 'until ss -Htln | grep -qE \"127\\.0\\.0\\.1\\]?:{m['phoneMcpPort']} \"; do sleep 0.2; done'")

            assert guest(f"stat -c '%U %a' {mycroft_state}").strip() == f"{user} 700"
            assert guest(f"stat -c '%U %a %s' {mycroft_state}/phone-token").strip() == f"{user} 600 64"
            token = guest(f"cat {mycroft_state}/phone-token").strip()
            assert len(token) == 64 and all(c in "0123456789abcdef" for c in token), token
            guest(f"rc=0; grep -rlFs -e {token} /etc || rc=$?; test $rc -eq 1")
            guest(f"systemctl restart {mycroft_unit}.service")
            assert guest(f"cat {mycroft_state}/phone-token").strip() == token, "a restart replaced the Mycroft phone token"
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            assert guest(f"stat -c '%U %a' {run_dir}").strip() == f"{user} 700"
            assert guest(f"stat -c '%U %a %F' {sock}").strip() == f"{user} 600 socket"
            for prefix in others:
                guest_fail(f"{prefix} ls {run_dir}")
                guest_fail(f"{prefix} socat -T3 - UNIX-CONNECT:{sock} </dev/null")

            mycroft_pid = main_pid(f"{mycroft_unit}.service")
            mycroft_env = guest(f"tr '\\0' '\\n' < /proc/{mycroft_pid}/environ").splitlines()
            for want in [
                f"HOME={home_m}",
                f"T3CODE_HOME={home_m}/.t3",
                f"MYCROFT_SOCKET={sock}",
                f"MYCROFT_BACKGROUND_TASKS_FILE={run_dir}/background-tasks.json",
                f"MYCROFT_STATE_DIR={mycroft_state}",
                f"MYCROFT_PHONE_TOKEN_FILE={mycroft_state}/phone-token",
                f"MYCROFT_MAIN_THREAD_FILE={home_m}/mycroft/{m['id']}/main-thread",
                f"MYCROFT_AGENT_MCP_PORT={m['phoneMcpPort']}",
                "MYCROFT_AGENT_NAME=Mycroft",
                f"MYCROFT_PUBLIC_URL=https://{user}.example.ts.net/mycroft",
                f"MYCROFT_PUSH_SUBJECT=https://{user}.example.ts.net/mycroft",
                f"MYCROFT_T3_URL=http://{guest_addr}:{m['t3Port']}",
                "MYCROFT_TITLES_URL=https://moot-llm.example.ts.net",
                "MISTRAL_API_KEY=TS_EGRESS_PLACEHOLDER_MISTRAL_API_KEY",
                "MYCROFT_STT_PROVIDERS=mistral",
                "MYCROFT_STT_CA_BUNDLE_FILE=/etc/ssl/certs/ca-certificates.crt",
            ]:
                assert want in mycroft_env, f"{want} missing from {mycroft_env}"
            assert any(e.startswith("MYCROFT_T3_BIN=/nix/store/") and e.endswith("/bin/t3") for e in mycroft_env), mycroft_env
            assert any(e.startswith("JAVA_TOOL_OPTIONS=") and f"-Dhttps.proxyHost={tap_host}" in e and f"-Dhttps.proxyPort={m['proxyPort']}" in e for e in mycroft_env), mycroft_env

            host.fail(f"{in_node} curl -s --connect-timeout 1 http://{guest_addr}:{m['t3Port']}/")
            splitter_root = host.succeed(f"{in_node} curl -s -w '\\n%{{http_code}}' {splitter}/")
            direct_root = guest(as_member(f"curl -s -w '\\n%{{http_code}}' http://{guest_addr}:{m['t3Port']}/"))
            splitter_body, splitter_code = splitter_root.rsplit("\n", 1)
            direct_body, direct_code = direct_root.rsplit("\n", 1)
            assert splitter_code == direct_code and splitter_code not in {"000", "502", "401"}, (splitter_code, direct_code)
            assert splitter_body == direct_body and len(splitter_body) > 0, (splitter_body[:200], direct_body[:200])
            guest(f"systemctl stop t3-{user}.service")
            assert status("/") == "502", "/ reached something other than the member's T3"
            assert status("/local/background-tasks/readiness") == "502", "splitter forwarded local readiness to Mycroft"
            guest(f"systemctl start t3-{user}.service")
            host.wait_until_succeeds(f"{in_node} curl -s -o /dev/null -w '%{{http_code}}' {splitter}/ | grep -qvE '^(000|502)$'", timeout=300)

            info = host.succeed(f"{in_node} curl -s -H 'Authorization: Bearer {token}' -H 'X-Forwarded-Proto: https' {splitter}/mycroft/info")
            assert info == "mycroft /mycroft/info https", info
            assert status("/mycroft/info") == "401", "mycroft-server accepted a phone without the token"
            assert host.succeed(f"dd if=/dev/zero bs=1M count=51 2>/dev/null | {in_node} curl -s -o /dev/null -w '%{{http_code}}' -X PUT -H 'Authorization: Bearer {token}' --data-binary @- {splitter}/mycroft/uploads/big || true").strip() == "413"
            assert guest(as_member(f"curl -s {mcp}")) == "mycroft-mcp"

            me = as_user(uid_m)
            guest(f"{me} {tcp(guest_addr, m['splitterPort'])}")
            guest(f"{me} {tcp('127.0.0.1', m['phoneMcpPort'])}")
            host.fail(f"{in_node} {tcp(guest_addr, m['phoneMcpPort'])}")
            guest_all_fail([
                cmd
                for prefix in others + [""]
                for cmd in (
                    f"{prefix} {tcp(guest_addr, m['splitterPort'])}",
                    f"{prefix} {tcp('127.0.0.1', m['phoneMcpPort'])}",
                )
            ])

            def assert_held():
                guest(f"ss -Htln | grep -qF '{guest_addr}:{m['splitterPort']} '")
                free_port = m["splitterPort"] + 1000
                script = ["set -e"]
                for idx, prefix in enumerate(others + [me]):
                    busy = f"TCP-LISTEN:{m['splitterPort']},bind={guest_addr},reuseaddr,reuseport"
                    free = f"TCP-LISTEN:{free_port + idx},bind={guest_addr},reuseaddr,reuseport"
                    script.append(f"rc=0; timeout 0.5 {prefix} socat -u {busy} /dev/null || rc=$?; test $rc -eq 1")
                    script.append(f"( rc=0; timeout 0.5 {prefix} socat -u {free} /dev/null || rc=$?; test $rc -eq 124 ) &")
                script.append("wait")
                guest("\n".join(script))

            guest(f"systemctl stop {splitter_unit}.service")
            guest_fail(f"systemctl is-active {splitter_unit}.service")
            assert_held()
            assert status("/") not in {"000", "502"}, "the next connection did not start the splitter"
            assert sorted(guest(f"systemctl show -p User -p ActiveState {splitter_unit}.service").split()) == ["ActiveState=active", f"User={user}"]

            guest(f"systemctl stop {mycroft_unit}.service")
            guest(f"! test -e {run_dir}")
            assert status("/mycroft/info") == "502", "the splitter reached a stopped mycroft-server"
            for prefix in others:
                guest_fail(f"{prefix} mkdir {run_dir}")
                guest(f"rc=0; timeout 3 {prefix} socat -u UNIX-LISTEN:{sock} /dev/null || rc=$?; test $rc -eq 1")
            guest(f"! test -e {run_dir}")
            source = f"{home_m}/mycroft/src/server/background-prompts.json"
            manifest = f"{run_dir}/background-tasks.json"
            guest(as_member("mkdir -p ~/mycroft/src/server"))
            member_write(source, '{"dreamerPrompt":"changed","reflectionPrompt":"test reflection"}')
            guest(f"systemctl start {mycroft_unit}.service")
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            guest(f"test ! -e {manifest}")
            assert status("/mycroft/info") == "401", "unverified prompts stopped the phone service"
            member_write(source, '${prompts}')
            guest(f"systemctl restart {mycroft_unit}.service")
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            assert guest(f"stat -c '%U %a' {manifest}").strip() == f"{user} 400"
            assert json.loads(guest(as_member(f"jq -c . {manifest}"))) == {
                "timeZone": "Europe/Berlin",
                "dreamerPrompt": "test dreamer",
                "reflectionPrompt": "test reflection",
                "mailPrompt": "test mail",
            }
            mycroft_pid = main_pid(f"{mycroft_unit}.service")

            host.succeed(f"timeout 600 ${mycroftUnchangedGuest.config.microvm.deploy.sshSwitch}/bin/microvm-switch {target}")
            assert guest("cat /etc/moot-wright-mycroft-noop").strip() == "1"
            assert main_pid(f"{mycroft_unit}.service") == mycroft_pid, "unchanged switch restarted mycroft-server"
            info = host.succeed(f"{in_node} curl -s -H 'Authorization: Bearer {token}' -H 'X-Forwarded-Proto: https' {splitter}/mycroft/info")
            assert info == "mycroft /mycroft/info https", info

            splitter_pid_v1 = main_pid(f"{splitter_unit}.service")
            host.succeed(f"timeout 600 ${mycroftUpgradedGuest.config.microvm.deploy.sshSwitch}/bin/microvm-switch {target}")
            upgraded_pid = main_pid(f"{mycroft_unit}.service")
            assert upgraded_pid != mycroft_pid and upgraded_pid != "0", f"package switch did not restart mycroft-server ({mycroft_pid} -> {upgraded_pid})"
            assert main_pid(f"{splitter_unit}.service") == splitter_pid_v1, "package switch unnecessarily restarted splitter"
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            guest(f"timeout 60 sh -c 'until ss -Htln | grep -qE \"127\\.0\\.0\\.1\\]?:{m['phoneMcpPort']} \"; do sleep 0.2; done'")
            assert guest(f"cat {mycroft_state}/phone-token").strip() == token, "package switch replaced the Mycroft phone token"
            assert guest(f"stat -c '%U %a' {run_dir}").strip() == f"{user} 700"
            assert guest(f"stat -c '%U %a %F' {sock}").strip() == f"{user} 600 socket"
            info_v2 = host.succeed(f"{in_node} curl -s -H 'Authorization: Bearer {token}' -H 'X-Forwarded-Proto: https' {splitter}/mycroft/info")
            assert info_v2 == "mycroft-v2 /mycroft/info https", info_v2

            guest(f"systemctl stop {mycroft_unit}.service")
            guest(f"! test -e {run_dir}")
            host.succeed(f"timeout 600 ${mycroftUpgradedGuest.config.microvm.deploy.sshSwitch}/bin/microvm-switch {target}")
            guest(f"systemctl is-active {mycroft_unit}.service")
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            assert guest(f"cat {mycroft_state}/phone-token").strip() == token, "switch start replaced the Mycroft phone token"
            info_restarted = host.succeed(f"{in_node} curl -s -H 'Authorization: Bearer {token}' -H 'X-Forwarded-Proto: https' {splitter}/mycroft/info")
            assert info_restarted == "mycroft-v2 /mycroft/info https", info_restarted
            guest(as_member(f"rm {source} && rmdir ~/mycroft/src/server"))
            guest(f"test -s {manifest}")

            host.succeed(f"timeout 600 ${cfg.microvm.deploy.sshSwitch}/bin/microvm-switch {target}")
            guest(f"systemctl is-active {mycroft_unit}.service")
            guest(f"timeout 60 sh -c 'until test -S {sock}; do sleep 0.2; done'")
            assert guest("cat /proc/sys/kernel/random/boot_id").strip() == boot_id, "the guest rebooted"
            info_restored = host.succeed(f"{in_node} curl -s -H 'Authorization: Bearer {token}' -H 'X-Forwarded-Proto: https' {splitter}/mycroft/info")
            assert info_restored == "mycroft /mycroft/info https", info_restored
            guest(f"test ! -e {manifest}")

    with subtest("a member with a mailbox gets himalaya, Neverest, their config and the sync timer; one without gets none"):
        egress_ca = "${mailCa}"
        mailbox = "${casey.id}"

        def placeholder(m, acct=None):
            suffix = m["id"] if acct is None else f"{m['id']}_{acct}"
            return "TS_EGRESS_PLACEHOLDER_MAIL_" + suffix.upper().replace("-", "_")

        def sync_unit(m, acct=None):
            return f"neverest-sync-{m['id']}" if acct is None else f"neverest-sync-{m['id']}-{acct}"

        def mail_accounts(m, acct=None):
            home_m = f"/home/{m['name']}"
            key = m["id"] if acct is None else acct
            neverest_all = tomllib.loads(guest(f"cat {home_m}/.config/neverest/config.toml"))["accounts"]
            himalaya_all = tomllib.loads(guest(f"cat {home_m}/.config/himalaya/config.toml"))["accounts"]
            assert set(neverest_all) == set(himalaya_all) == {m["id"], "mycroft"}, (neverest_all, himalaya_all)
            neverest, himalaya = neverest_all[key], himalaya_all[key]
            assert himalaya["pimdir"]["root"] == neverest["store"]["root"], "himalaya reads another store than Neverest syncs"
            return neverest, himalaya

        def timer_sync(m, acct=None):
            unit = sync_unit(m, acct)
            as_member = lambda cmd: as_login(m["name"], cmd)
            before = guest(as_member(f"systemctl --user show -P ConditionTimestampMonotonic {unit}.service")).strip()
            drop = f"/run/user/{m['uid']}/systemd/user/{unit}.timer.d"
            guest(as_member(f"install -d {drop} && printf '[Timer]\nOnActiveSec=1\n' > {drop}/now.conf && systemctl --user daemon-reload && systemctl --user restart {unit}.timer"))
            done = f'test "$(systemctl --user show -P ConditionTimestampMonotonic {unit}.service)" != {before} && test "$(systemctl --user show -P ActiveState {unit}.service)" != activating'
            host.wait_until_succeeds(f"{ssh} {shlex.quote(as_member(done))}", timeout=180)
            guest(as_member(f"systemctl --user stop {unit}.timer && rm -r {drop} && systemctl --user daemon-reload"))
            return guest(as_member(f"systemctl --user show -p ConditionResult -p Result {unit}.service"))

        for m in members:
            user, home_m = m["name"], f"/home/{m['name']}"
            as_member = lambda cmd: as_login(user, cmd)
            if m["id"] != mailbox:
                guest(f"! test -e {home_m}/.config/neverest && ! test -e {home_m}/.config/himalaya")
                guest_fail(as_member("command -v neverest"))
                guest_fail(as_member("command -v himalaya"))
                guest_fail(as_member("systemctl --user list-timers --no-legend 'neverest-sync*' | grep ."))
                continue
            assert "himalaya v3.0.0" in guest(as_member("himalaya --version")), "himalaya is not 3.0"
            assert "neverest v1.0.0" in guest(as_member("neverest --version")), "Neverest is not 1.0"
            login = {"username": "casey@example.org", "password": {"raw": placeholder(m)}}
            neverest, himalaya = mail_accounts(m)
            root = neverest["store"]["root"]
            assert root.startswith(f"{home_m}/mail/casey@example.org-"), root
            assert neverest == {
                "store": {"root": root},
                "proxy": {"url": f"http://{tap_host}:{m['proxyPort']}"},
                "tls": {"cert": egress_ca},
                "imap": {"server": "imaps://imap.example.org:993", "sasl": {"plain": login}},
                "smtp": {"server": "smtps://smtp.example.org:465", "sasl": {"plain": login}},
            }, neverest
            assert himalaya == {
                "default": True,
                "email": "casey@example.org",
                "pimdir": {"root": root},
                "message": {"send": {"save-copy": True}},
            }, himalaya
            extra_login = {"username": "mycroft@example.org", "password": {"raw": placeholder(m, "mycroft")}}
            extra_neverest, extra_himalaya = mail_accounts(m, "mycroft")
            extra_root = extra_neverest["store"]["root"]
            assert extra_root.startswith(f"{home_m}/mail/mycroft@example.org-") and extra_root != root, extra_root
            assert extra_neverest == {
                "store": {"root": extra_root},
                "proxy": {"url": f"http://{tap_host}:{m['proxyPort']}"},
                "tls": {"cert": egress_ca},
                "imap": {"server": "imaps://imap.example.org:993", "sasl": {"plain": extra_login}},
                "smtp": {"server": "smtps://smtp.example.org:465", "sasl": {"plain": extra_login}},
            }, extra_neverest
            assert extra_himalaya == {
                "email": "mycroft@example.org",
                "pimdir": {"root": extra_root},
                "message": {"send": {"save-copy": True}},
            }, extra_himalaya
            for acct in [None, "mycroft"]:
                guest(as_member(f"systemctl --user is-active {sync_unit(m, acct)}.timer"))
                timer = guest(as_member(f"systemctl --user show -p TimersCalendar {sync_unit(m, acct)}.timer"))
                assert "OnCalendar=*-*-* *:00/5:00" in timer, timer
                show = timer_sync(m, acct)
                assert "ConditionResult=no" in show, f"the timer synced before neverest init ({acct}): {show}"
            guest(f"! test -e {home_m}/mail")
        for m in members:
            for other in members:
                if other is not m:
                    for acct in [None, "mycroft"]:
                        guest(f"rc=0; grep -rlFs -e {placeholder(other, acct)} /home/{m['name']} || rc=$?; test $rc -eq 1")

    with subtest("only the member's main Mycroft thread in Claude Code and Pi recalls and retains, in its own bank through its own proxy"):
        fixture = "/run/hindsight-test"
        member_nodes = [member_unit(m) for m in members]
        host.succeed(f"systemctl stop {' '.join(member_nodes)}")
        for m in members:
            guest(as_login(m["name"], "systemctl --user stop harness-plugins-sync.timer harness-plugins-sync.service"))
        openssl = "${lib.getExe pkgs.openssl}"
        host.succeed(" && ".join([
            f"install -d -m 0755 {fixture}",
            f"cd {fixture}",
            f"{openssl} req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -days 1 -subj /CN=test-ca -keyout ca.key -out ca.pem",
            f"{openssl} req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -subj /CN=front -keyout front.key -out front.csr",
            "printf 'subjectAltName=DNS:moot-hindsight.example.ts.net' > san",
            f"{openssl} x509 -req -in front.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 1 -extfile san -out front.pem",
        ]))
        ca = base64.b64encode(host.succeed(f"cat {fixture}/ca.pem").encode()).decode()
        guest(f"echo {ca} | base64 -d > /run/hindsight-test-ca.pem && chmod 0644 /run/hindsight-test-ca.pem")
        for m in members:
            fact = f"{m['id']} likes rhubarb crumble"
            host.succeed(f"systemd-run --unit=hindsight-front-{m['id']} {in_node} ${lib.getExe pkgs.python3} ${hindsightFront} {tap_host} {m['proxyPort']} {fixture}/front.pem {fixture}/front.key {fixture}/{m['id']}.jsonl {m['bank']} {shlex.quote(fact)}")
            host.wait_until_succeeds(f"{in_node} ss -Hltn | grep -qF {tap_host}:{m['proxyPort']}")

        def requests(m):
            return [json.loads(line) for line in host.succeed(f"cat {fixture}/{m['id']}.jsonl 2>/dev/null || true").splitlines()]

        def run_hook(runner, command, payload, env):
            data = base64.b64encode(json.dumps(payload).encode()).decode()
            return guest(runner(f"echo {data} | base64 -d | env {env} NODE_EXTRA_CA_CERTS=/run/hindsight-test-ca.pem {command}"))

        def silent(m, runner, command, payload, env, why):
            trace = run_hook(runner, f"strace -f -qq -e trace=connect {command} 2>&1", payload, env)
            assert "AF_INET" not in trace, f"{why}: {trace}"
            assert requests(m) == [], f"{why}: the front received {requests(m)}"

        def write_transcript(path, lines):
            data = base64.b64encode("".join(json.dumps(line) + "\n" for line in lines).encode()).decode()
            guest(f"echo {data} | base64 -d > {path} && chmod 0644 {path}")

        statement, reply, question = "My favourite pudding is rhubarb crumble.", "Noted, rhubarb crumble it is.", "What pudding do I like?"
        for m in members:
            user, home_m, bank = m["name"], f"/home/{m['name']}", m["bank"]
            as_member = lambda cmd: as_login(user, cmd)
            fact = f"{m['id']} likes rhubarb crumble"
            settings_path = f"{home_m}/.config/claude/settings.json"
            settings = json.loads(guest(f"cat {settings_path}"))
            stale = "/nix/store/00000000000000000000000000000000-hindsight-claude-stop-hook"
            lookalike = f"{home_m}/bin/hindsight-claude-stop-hook"
            newline_lookalike = stale + "\n"
            mine = {"hooks": [{"type": "command", "command": f"{home_m}/session-start.sh"}]}
            settings["hooks"]["SessionStart"].insert(0, mine)
            settings["hooks"]["Stop"].insert(0, {"matcher": "", "hooks": [{"type": "command", "command": c} for c in [f"{home_m}/stop.sh", stale, lookalike, newline_lookalike]]})
            settings["hooks"]["PreToolUse"] = [{"matcher": "Bash", "hooks": [{"type": "command", "command": f"{home_m}/pre-tool.sh"}]}]
            data = base64.b64encode(json.dumps(settings).encode()).decode()
            guest(f"echo {data} | base64 -d > {settings_path}")
            for _ in range(2):
                guest(f"systemctl restart moot-wright-config-{user}.service")
                groups = json.loads(guest(f"cat {settings_path}"))["hooks"]
                commands = {event: [[h["command"] for h in g["hooks"]] for g in gs] for event, gs in groups.items()}
                assert commands["SessionStart"] == [[f"{home_m}/session-start.sh"], [hook_command(groups, "SessionStart")]], commands
                assert commands["PreToolUse"] == [[f"{home_m}/pre-tool.sh"]], commands
                assert commands["Stop"] == [[f"{home_m}/stop.sh", lookalike, newline_lookalike], [hook_command(groups, "Stop")]], commands
                assert groups["Stop"][0]["matcher"] == "", groups
                assert commands["UserPromptSubmit"] == [[hook_command(groups, "UserPromptSubmit")]], commands
            claude = {event: hook_command(groups, event) for event in hindsight_scripts}

            transcript = f"/tmp/{user}-claude.jsonl"
            write_transcript(transcript, [
                {"type": "user", "sessionId": f"claude-{m['id']}", "timestamp": "2026-12-13T10:00:00Z", "message": {"role": "user", "content": statement}},
                {"type": "assistant", "sessionId": f"claude-{m['id']}", "timestamp": "2026-12-13T10:00:05Z", "message": {"role": "assistant", "content": [{"type": "text", "text": reply}]}},
            ])
            session = f"claude-{m['id']}"
            common = {"session_id": session, "cwd": f"{home_m}/mycroft/{m['id']}", "transcript_path": transcript, "model": "m", "permission_mode": "default"}
            turn = {
                "SessionStart": common | {"hook_event_name": "SessionStart", "source": "startup"},
                "UserPromptSubmit": common | {"hook_event_name": "UserPromptSubmit", "prompt": question},
                "Stop": common | {"hook_event_name": "Stop", "stop_hook_active": False, "last_assistant_message": reply},
            }

            main_thread = f"{home_m}/mycroft/{m['id']}/main-thread"
            main_id = f"thread-main-{m['id']}"

            def record_main(content):
                data = base64.b64encode(content.encode()).decode()
                guest(as_member(f"mkdir -p {home_m}/mycroft/{m['id']} && echo {data} | base64 -d > {main_thread}"))

            delegated = "thread:delegated-task:x"
            as_member_fast = f"{as_user(m['uid'])} env HOME={home_m} USER={user}"
            as_wright_fast = f"{as_wright} env HOME={home} USER={name}"
            cases = [
                (f"{main_id}\n", as_member_fast, "T3CODE_THREAD_ID=thread-other", "another thread"),
                (f"{main_id}\n", as_member_fast, "-u T3CODE_THREAD_ID", "no thread id"),
                (f"{delegated}\n", as_member_fast, f"T3CODE_THREAD_ID={delegated}", "a delegated thread, even when recorded"),
                (None, as_member_fast, f"T3CODE_THREAD_ID={main_id}", "no main-thread file"),
                ("", as_member_fast, f"T3CODE_THREAD_ID={main_id}", "an empty main-thread file"),
                (f"{main_id}\n{main_id}\n", as_member_fast, f"T3CODE_THREAD_ID={main_id}", "a malformed main-thread file"),
                (f"{main_id} x\n", as_member_fast, f"T3CODE_THREAD_ID={main_id}", "a main-thread file with two words"),
                (f"{main_id}\x00x\n", as_member_fast, f"T3CODE_THREAD_ID={main_id}x", "a main-thread file with a NUL byte"),
                (f"{main_id}\n", as_wright_fast, f"T3CODE_THREAD_ID={main_id}", "the base wright"),
                (f"{main_id}\n", "env", f"T3CODE_THREAD_ID={main_id}", "root"),
            ]
            batch = ["set -e", f"mkdir -p {home_m}/mycroft/{m['id']}", f"chown -R {m['uid']}:{m['uid']} {home_m}/mycroft"]
            for event, payload in turn.items():
                p64 = base64.b64encode(json.dumps(payload).encode()).decode()
                batch.append(f"echo {p64} | base64 -d > /tmp/turn-{event}.json")
            for idx, (content, runner_prefix, env_arg, why) in enumerate(cases):
                batch.append(f"rm -f {main_thread}")
                if content is not None:
                    c64 = base64.b64encode(content.encode()).decode()
                    batch.append(f"echo {c64} | base64 -d > {main_thread} && chown {m['uid']}:{m['uid']} {main_thread}")
                for event in hindsight_scripts:
                    batch.append(
                        f"out=$({runner_prefix} env {env_arg} NODE_EXTRA_CA_CERTS=/run/hindsight-test-ca.pem "
                        f"strace -f -qq -e trace=connect {claude[event]} < /tmp/turn-{event}.json 2>&1)"
                    )
                    batch.append(f'case "$out" in *AF_INET*) echo "LEAK {why} {event}: $out" >&2; exit 1 ;; esac')
            guest("\n".join(batch))
            assert requests(m) == [], f"negative cases reached front: {requests(m)}"
            guest(f"! test -e {home_m}/.hindsight/coding-agents-logs")

            record_main(f"  {main_id}\n")
            env = f"T3CODE_THREAD_ID={main_id}"
            out = run_hook(as_member, f"strace -f -qq -o /tmp/{user}-connect -e trace=connect {claude['UserPromptSubmit']}", turn["UserPromptSubmit"], env)
            injected = json.loads(out)["hookSpecificOutput"]["additionalContext"]
            assert fact in injected, injected
            connects = [line for line in guest(f"cat /tmp/{user}-connect").splitlines() if "AF_INET" in line]
            proxy = f'sin_port=htons({m["proxyPort"]}), sin_addr=inet_addr("{tap_host}")'
            assert connects and all(proxy in line for line in connects), connects
            before = len(requests(m))
            run_hook(as_member, claude["Stop"], turn["Stop"], env)
            retains = [r for r in requests(m)[before:] if r["method"] == "POST" and r["path"] == f"/v1/default/banks/{bank}/memories"]
            assert len(retains) == 1, requests(m)[before:]
            [item] = json.loads(retains[0]["body"])["items"]
            assert statement in item["content"] and reply in item["content"], item
            assert item["document_id"] == f"conversation:{session}", item
            assert f"member:{m['id']}" in item["tags"], item
            diag = [json.loads(line) for line in guest(f"cat {home_m}/.hindsight/coding-agents-logs/diag.jsonl").splitlines()]
            events = {e["event"] for e in diag if e["harness"] == "claude-code"}
            assert "inject_recall" in events and "retain_ok" in events, diag
            assert not any(e["event"].endswith("_failed") for e in diag), diag

            settings = json.loads(guest(f"cat {home_m}/.t3/userdata/settings.json"))
            assert settings["environmentName"] == m["name"], settings
            provider = settings["providerInstances"]["pi"]
            launcher = provider["config"]["binaryPath"]
            pi_dir = next(v["value"] for v in provider["environment"] if v["name"] == "PI_CODING_AGENT_DIR")
            for profile in ["pi", "pi-t3"]:
                packages = json.loads(guest(f"cat {home_m}/.config/{profile}/agent/settings.json"))["packages"]
                assert not any("epimetheus" in p for p in packages), packages

            def launch_pi(thread, mode="other", args=""):
                return guest(as_member(
                    f"PI_CODING_AGENT_DIR={pi_dir} T3CODE_THREAD_ID={thread} "
                    f"NODE_EXTRA_CA_CERTS=/run/hindsight-test-ca.pem timeout 90 python3 /etc/pi-memory.py "
                    f"{launcher} {shlex.quote(fact)} {mode} {args}"
                )).strip()

            before = len(requests(m))
            guest(f"rm -f {main_thread}")
            session_file = launch_pi(main_id).splitlines()[-1]
            record_main(f"{delegated}\n")
            launch_pi(delegated)
            record_main(f"{main_id}\nother\n")
            launch_pi(main_id)
            record_main(f"{main_id}\n")
            launch_pi("thread-other")
            launch_pi(main_id, args=f"--fork {shlex.quote(session_file)}")
            assert not requests(m)[before:], requests(m)[before:]

            launch_pi(main_id, "main")
            path = f"/v1/default/banks/{bank}/memories"
            posts = [r for r in requests(m)[before:] if r["method"] == "POST"]
            assert [r["path"] for r in posts] == [path + "/recall"] * 3 + [path], posts
            assert "Pi test question 0" in json.loads(posts[0]["body"])["query"], posts
            [item] = json.loads(posts[-1]["body"])["items"]
            assert "Pi test question 0" in item["content"] and "Pi test reply" in item["content"], item
            tag = f"member:{m['id']}"
            assert fact not in item["content"] and tag in item["tags"], item
            assert item["observation_scopes"] == [[tag]], item

            seen = requests(m)
            assert all(r["status"] == 200 for r in seen), seen
            assert all(r["authorization"] == "Bearer tailnet" for r in seen if r["path"] != "/health"), seen
            assert all(r["path"] in ("/health", "/version", "/v1/version") or r["path"].startswith(f"/v1/default/banks/{bank}/") for r in seen), seen
            guest(f"rm -rf {home_m}/mycroft/{m['id']}")
        guest("rm -f /run/hindsight-test-ca.pem /tmp/wright-*")
        host.succeed(f"systemctl stop {' '.join('hindsight-front-' + m['id'] for m in members)}")
        host.succeed(f"systemctl start {' '.join(member_nodes)}")
        for m in members:
            guest(as_login(m["name"], "systemctl --user start harness-plugins-sync.timer"))

    with subtest("Neverest syncs, pushes flags and sends through the member's own proxy, naming hosts it never resolves"):
        m = next(m for m in members if m["id"] == mailbox)
        user, home_m = m["name"], f"/home/{m['name']}"
        as_member = lambda cmd: as_login(user, cmd)
        fixture = "/run/mail-test"
        pki = "${mailPki}"
        mail = "${lib.getExe pkgs.python3} ${./fixtures/moot-wright/mail.py}"
        member_nodes = [member_unit(x) for x in members]
        host.succeed(f"systemctl stop {' '.join(member_nodes)}")
        host.succeed(f"install -d -m 0755 {fixture}")
        seed = "From: alice@example.net\\r\\nTo: casey@example.org\\r\\nSubject: rhubarb crumble\\r\\nMessage-ID: <seed@example.net>\\r\\nDate: Sun, 13 Dec 2026 10:00:00 +0000\\r\\n\\r\\nBring a spoon.\\r\\n"
        extra_seed = "From: digest@example.net\\r\\nTo: mycroft@example.org\\r\\nSubject: weekly newsletter\\r\\nMessage-ID: <digest@example.net>\\r\\nDate: Sun, 13 Dec 2026 11:00:00 +0000\\r\\n\\r\\nEvents this week.\\r\\n"
        host.succeed(f"install -d /home/casey/Maildir/new /home/casey/Maildir/cur /home/casey/Maildir/tmp && printf '{seed}' > /home/casey/Maildir/new/1.seed && chown -R casey:users /home/casey/Maildir")
        host.succeed(f"install -d /home/mycroft/Maildir/new /home/mycroft/Maildir/cur /home/mycroft/Maildir/tmp && printf '{extra_seed}' > /home/mycroft/Maildir/new/1.seed && chown -R mycroft:users /home/mycroft/Maildir")
        host.succeed("systemctl start dovecot.service")
        host.succeed(f"systemd-run --unit=mail-smtp {in_node} {mail} smtp 127.0.0.1 465 {pki}/smtp.pem {pki}/smtp.key {fixture}/smtp.jsonl")
        host.succeed(f"systemd-run --unit=mail-proxy {in_node} {mail} proxy {tap_host} {m['proxyPort']} {fixture}/proxy.jsonl imap.example.org:993=127.0.0.1:993,smtp.example.org:465=127.0.0.1:465")
        for port in [993, 465, m["proxyPort"]]:
            host.wait_until_succeeds(f"{in_node} ss -Hltn 'sport = :{port}' | grep -q .")

        def jsonl(name):
            return [json.loads(line) for line in host.succeed(f"cat {fixture}/{name} 2>/dev/null || true").splitlines()]

        def mail_connects():
            plugin_sync = {"method": "CONNECT", "target": "moot-git.example.ts.net:443", "routed": False}
            return [c for c in jsonl("proxy.jsonl") if c != plugin_sync]

        rejected = member_rejects(m)

        guest(as_member(f"systemctl --user stop {sync_unit(m)}.timer {sync_unit(m, 'mycroft')}.timer"))
        assert "successfully initialized" in guest(as_member(f"neverest -a {m['id']} init")), "neverest init failed"
        show = timer_sync(m)
        assert "ConditionResult=yes" in show and "Result=success" in show, f"the timer's sync did not run after init: {show}"
        extra_show = timer_sync(m, "mycroft")
        assert "ConditionResult=no" in extra_show, f"the extra timer synced before its own init: {extra_show}"
        assert "successfully initialized" in guest(as_member("neverest -a mycroft init")), "neverest -a mycroft init failed"
        extra_show = timer_sync(m, "mycroft")
        assert "ConditionResult=yes" in extra_show and "Result=success" in extra_show, f"the extra timer did not run after init: {extra_show}"
        envelopes = json.loads(guest(as_member("himalaya envelope list --json")))["envelopes"]
        assert [e["subject"] for e in envelopes] == ["rhubarb crumble"], envelopes
        extra_envelopes = json.loads(guest(as_member("himalaya -a mycroft envelope list --json")))["envelopes"]
        assert [e["subject"] for e in extra_envelopes] == ["weekly newsletter"], extra_envelopes
        [received] = envelopes
        guest(as_member(f"himalaya flag add --flag seen {received['id']}"))
        reply = base64.b64encode(b"From: casey@example.org\r\nTo: alice@example.net\r\nSubject: crumble reply\r\n\r\nSpoon packed.\r\n").decode()
        sent = json.loads(guest(as_member(f"echo {reply} | base64 -d | himalaya message send --json")))
        assert sent["queued"] and not sent["sent"], f"himalaya sent instead of queueing: {sent}"
        assert not [s for s in jsonl("smtp.jsonl") if "auth" in s], "a send left before the sync"
        guest(as_member(f"neverest -a {m['id']} sync"))

        [submitted] = [s for s in jsonl("smtp.jsonl") if "auth" in s]
        assert submitted["auth"] == {"mechanism": "PLAIN", "user": "casey@example.org", "password": placeholder(m)}, submitted
        assert submitted["rcpt"] == ["RCPT TO:<alice@example.net>"] and "Subject: crumble reply" in submitted["data"], submitted
        server = host.succeed("doveadm fetch -u casey 'mailbox flags hdr.subject' all")
        assert "mailbox: INBOX\nflags: \\Seen\nhdr.subject: rhubarb crumble" in server, server
        assert "mailbox: Sent\nflags: \\Seen\nhdr.subject: crumble reply" in server, server
        connects = mail_connects()
        assert connects and {c["target"] for c in connects} == {"imap.example.org:993", "smtp.example.org:465"}, connects
        assert member_rejects(m) == rejected, "a mail tool tried a path other than the member's proxy, such as a local DNS lookup"

    with subtest("a changed mailbox gets a fresh store, and the timer leaves the old one and its queued send alone"):
        old_root = mail_accounts(m)[0]["store"]["root"]
        reply = base64.b64encode(b"From: casey@example.org\r\nTo: alice@example.net\r\nSubject: stranded\r\n\r\nStays queued.\r\n").decode()
        sent = json.loads(guest(as_member(f"echo {reply} | base64 -d | himalaya message send --json")))
        assert sent["queued"] and not sent["sent"], f"himalaya sent instead of queueing: {sent}"
        snapshot = lambda: guest(f"cd {old_root} && find . -type f -print0 | sort -z | xargs -0 sha256sum")
        kept = snapshot()
        submissions, connects = len(jsonl("smtp.jsonl")), len(mail_connects())

        host.succeed(f"timeout 600 ${movedGuest.config.microvm.deploy.sshSwitch}/bin/microvm-switch {target}")
        neverest, _ = mail_accounts(m)
        root = neverest["store"]["root"]
        assert root.startswith(f"{home_m}/mail/casey@example.com-"), root
        guest(f"! test -e {root}")
        show = timer_sync(m)
        assert "ConditionResult=no" in show, f"the timer synced a store initialized for another mailbox: {show}"
        assert snapshot() == kept, "the old store changed after its mailbox did"
        assert len(jsonl("smtp.jsonl")) == submissions, "SMTP activity after the mailbox changed"
        after = mail_connects()
        assert len(after) == connects, f"proxy activity after the mailbox changed: {after[connects:]}"

        host.succeed(f"timeout 600 ${cfg.microvm.deploy.sshSwitch}/bin/microvm-switch {target}")
        assert guest("cat /proc/sys/kernel/random/boot_id").strip() == boot_id, "the guest rebooted"
        guest("NIX_REMOTE=daemon nix-store -q --hash /run/current-system")
        assert mail_accounts(m)[0]["store"]["root"] == old_root
        guest(f"rm -rf {home_m}/mail")
        host.succeed("systemctl stop dovecot.service mail-smtp.service mail-proxy.service")
        host.succeed(f"systemctl start {' '.join(member_nodes)}")

    with subtest("a member reaches only its own node's proxy, and each T3 only its owner"):
        nodes = [node] + [member_unit(m) for m in members]
        host.succeed(f"systemctl stop {' '.join(nodes)}")
        host.succeed(f"systemd-run --unit=member-capture-tcp {in_node} ${lib.getExe pkgs.socat} TCP-LISTEN:15001,bind=127.0.0.1,ip-transparent,reuseaddr,fork SYSTEM:'echo captured'")
        host.succeed(f"systemd-run --unit=member-capture-udp {in_node} ${lib.getExe pkgs.socat} -u UDP-RECV:15001,bind=127.0.0.1,ip-transparent,reuseaddr OPEN:/run/member-captured-udp,creat,append")
        proxies = {"base": 1056} | {m["id"]: m["proxyPort"] for m in members}
        for who, port in proxies.items():
            host.succeed(f"systemd-run --unit=member-proxy-probe-{who} {in_node} ${lib.getExe pkgs.socat} TCP-LISTEN:{port},bind={tap_host},reuseaddr,fork SYSTEM:'echo hit >> /run/proxy-hits-{who}; echo proxy-{who}'")
            host.wait_until_succeeds(f"{in_node} ss -Hltn | grep -qF {tap_host}:{port}", timeout=10)
        t3_ports = {"base": (uid, 3780)} | {m["id"]: (m["uid"], m["t3Port"]) for m in members}
        deny_probes = []
        udp_cmds = []
        for m in members:
            me = as_user(m["uid"])
            assert guest(f"{me} {tcp(tap_host, m['proxyPort'])}").strip() == f"proxy-{m['id']}", m
            guest(f"{me} {tcp(guest_addr, m['t3Port'])}")
            assert guest(f"{me} {tcp('127.0.0.1', 7000)}").strip() == "guest", "loopback"
            for who, port in proxies.items():
                if who != m["id"]:
                    deny_probes.append(f"{me} {tcp(tap_host, port)}")
            for who, (_, port) in t3_ports.items():
                if who != m["id"]:
                    deny_probes.append(f"{me} {tcp(guest_addr, port)}")
            for label, (addr, port) in targets.items():
                deny_probes.append(f"{me} {tcp(addr, port)}")
            udp_cmds.extend([
                f"{me} sh -c {shlex.quote(udp('member-' + m['id'], '198.51.100.10', 9999))} || true",
                f"{me} sh -c {shlex.quote(udp('member-dns-' + m['id'], '198.51.100.10', 53))} || true",
                f"{me} sh -c {shlex.quote(udp('member-proxy-' + m['id'], tap_host, m['proxyPort']))} || true",
            ])
        for owner, (owner_uid, port) in t3_ports.items():
            for other, (other_uid, _) in t3_ports.items():
                if other != owner:
                    deny_probes.append(f"{as_user(other_uid)} {tcp(guest_addr, port)}")
            deny_probes.append(tcp(guest_addr, port))
        builder = as_user(guest("id -u nixbld1").strip())
        for m in members:
            for prefix in [as_wright, builder, ""]:
                deny_probes.append(f"{prefix} {tcp(tap_host, m['proxyPort'])}")
        guest_all_fail(deny_probes)
        guest("\n".join(udp_cmds))
        guest(f"{as_wright} {tcp(guest_addr, 3780)}")
        assert guest(f"{as_wright} {tcp('198.51.100.10', 80)}").strip() == "captured", "the stead's own wright lost its capture"
        guest("sysctl -qw net.ipv6.conf.uplink.disable_ipv6=0 && ip -6 addr add fd00::3/64 dev uplink nodad && ip -6 route replace default dev uplink")
        for m in members:
            before = member_rejects(m)
            guest_fail(f"{as_user(m['uid'])} socat -T1 - 'TCP6:[2001:db8::10]:80,connect-timeout=1' </dev/null")
            assert member_rejects(m) > before, f"the guest firewall did not reject {m['name']}'s IPv6"
        guest("ip -6 addr del fd00::3/64 dev uplink")
        for m in members:
            before = member_rejects(m)
            guest(f"{as_user(m['uid'])} timeout 1 getent hosts member-dns-{m['id']}.example || true")
            assert member_rejects(m) > before, f"{m['name']}'s hostname lookup left under another uid"
        for m in members:
            user = m["name"]
            host.succeed("rm -f /run/proxy-hits-*")
            guest(f"{as_login(user, 'timeout 120 systemctl --user start harness-plugins-sync.service')} || true")
            show = dict(
                line.split("=", 1)
                for line in guest(as_login(user, "systemctl --user show -p ConditionResult -p EnvironmentFiles -p ExecMainStartTimestampMonotonic harness-plugins-sync.service")).splitlines()
                if "=" in line
            )
            assert show["ConditionResult"] == "yes", show
            assert f"/etc/moot-wright/{user}.env" in show["EnvironmentFiles"], show
            assert int(show["ExecMainStartTimestampMonotonic"]) > 0, show
            host.wait_until_succeeds(f"test -s /run/proxy-hits-{m['id']}", timeout=30)
            hits = host.succeed("cd /run && ls proxy-hits-*").split()
            assert hits == [f"proxy-hits-{m['id']}"], f"{user}'s plugin sync left through {hits}"
        # The stub stands in for the real sync: it records who ran it, then
        # reaches the forge over HTTPS as the real one clones.
        stub = base64.b64encode(b"""#!/usr/bin/env bb
    (require '[babashka.process :as p])
    (spit (str (System/getenv "HOME") "/mycroft/ran")
          (str (System/getProperty "user.name") " " (System/getenv "MYCROFT_HOME_DOMAIN")))
    (p/shell {:continue true} "git" "ls-remote" "https://git.example.test/sc/mycroft.git")
    """).decode()
        for m in members:
            user = m["name"]
            sync = "systemctl --user show -p ConditionResult -p Result mycroft-sync.service"
            guest(as_login(user, "systemctl --user start mycroft-sync.service"))
            assert "ConditionResult=no" in guest(as_login(user, sync)), "the sync ran before the first clone"
            guest(as_login(user, " && ".join([
                "git init -q --bare ~/mycroft/origin.git",
                "git clone -q ~/mycroft/origin.git ~/mycroft/src 2>/dev/null",
                "mkdir ~/mycroft/src/bin",
                f"echo {stub} | base64 -d > ~/mycroft/src/bin/mycroft-sync",
                "chmod +x ~/mycroft/src/bin/mycroft-sync",
                "git -C ~/mycroft/src add -A",
                "git -C ~/mycroft/src commit -qm stub",
                "git -C ~/mycroft/src push -qu origin main",
            ])))
            host.succeed("rm -f /run/proxy-hits-*")
            guest(as_login(user, "timeout 120 systemctl --user start mycroft-sync.service"))
            show = guest(as_login(user, sync))
            assert "ConditionResult=yes" in show and "Result=success" in show, show
            assert guest(f"cat /home/{user}/mycroft/ran").strip() == f"{user} example.test"
            host.wait_until_succeeds(f"test -s /run/proxy-hits-{m['id']}", timeout=30)
            hits = host.succeed("cd /run && ls proxy-hits-*").split()
            assert hits == [f"proxy-hits-{m['id']}"], f"{user}'s Mycroft sync left through {hits}"
        guest(f"install -D -m 755 -o {name} /home/{members[0]['name']}/mycroft/src/bin/mycroft-sync {home}/mycroft/src/bin/mycroft-sync")
        wright("systemctl --user start mycroft-sync.service")
        assert "ConditionResult=no" in wright("systemctl --user show -p ConditionResult mycroft-sync.service"), "the base wright ran the Mycroft sync"
        wright(f"! test -e {home}/mycroft/ran")
        guest(udp("root-udp", "198.51.100.10", 9999))
        host.wait_until_succeeds("grep -aq root-udp /run/member-captured-udp")
        host.succeed("sleep 0.5; ! grep -aq member /run/member-captured-udp")
        host.succeed(f"systemctl stop member-capture-tcp member-capture-udp {' '.join('member-proxy-probe-' + w for w in proxies)}")
        host.succeed(f"systemctl start {' '.join(nodes)}")

    with subtest("the members-only node answers LocalAPI with proxy and capture flags but no HTTPS mapping"):
        drop = f"/run/systemd/system/{node}.d"
        host.succeed(f"mkdir -p {drop} && printf '[Service]\\nEnvironmentFile=/etc/members-only.env\\n' > {drop}/members-only.conf")
        host.succeed(f"systemctl daemon-reload && systemctl restart {node}")
        host.wait_for_unit(node)
        check_base_node()
        host.wait_until_succeeds(f"grep -azqx -- -no-default-https /proc/$(systemctl show -P MainPID {node})/cmdline")
        cmdline = host.succeed(f"tr '\\0' ' ' < /proc/{host_pid(node)}/cmdline")
        assert "-https-port" not in cmdline and "-ssh-stdio" not in cmdline, cmdline
        assert f"-http-proxy {tap_host}:1056 " in cmdline, cmdline
        assert "-transparent-tcp 127.0.0.1:15001 -transparent-udp 127.0.0.1:15001 " in cmdline, cmdline

    with subtest("the node runs only while the host firewall is loaded"):
        host.succeed("systemctl reload nftables.service")
        assert guest("cat /proc/sys/kernel/random/boot_id").strip() == boot_id, "a firewall reload restarted the guest"
        host.succeed("systemctl stop nftables.service")
        host.fail("nft list table inet moot-nodes")
        for unit in [f"moot-node-netns@{name}", f"microvm@{name}", f"microvm-tap-interfaces@{name}", f"moot-node@{name}"]:
            host.fail(f"systemctl is-active {unit}.service")
        for m in members:
            host.fail(f"systemctl is-active {member_unit(m)}")
        host.fail(f"ip netns list | grep -qw {netns}")
        host.succeed("systemctl start nftables.service")
        host.succeed(f"systemctl start microvm@{name}.service")
        host.wait_until_succeeds(f"{ssh} true", timeout=600)
        host.wait_for_unit(node)
        for m in members:
            host.wait_for_unit(member_unit(m))
        host.succeed(f"{in_node} nft list table inet moot-node")
        guest_fail(tcp("198.51.100.10", 80))
        guest_fail(tcp(tap_host, 8080))
  '';
}

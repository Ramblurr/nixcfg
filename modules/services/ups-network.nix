{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.networking) hostName;
  cfg =
    config.site.ups or {
      server = null;
      clients = { };
    };
  net = "mgmt";
  serverAddress = lib.head config.site.net.${net}.hosts4.${cfg.server};
  clientUser = "upsclient";
  passwordFile = config.sops.secrets.nutClientPassword.path;
  isServer = hostName == cfg.server;
  isClient = cfg.clients ? ${hostName};
  minutes = cfg.clients.${hostName};

  wakeClients = lib.attrNames (lib.filterAttrs (_: m: m != null) cfg.clients);
  wakeInterface =
    host:
    let
      phys = lib.attrNames (
        lib.filterAttrs (_: i: i.type == "phys") config.site.hosts.${host}.interfaces
      );
    in
    assert lib.assertMsg (
      lib.length phys == 1
    ) "site.ups: ${host} needs exactly one physical interface for Wake-on-LAN, found ${toString phys}";
    lib.head phys;
  wakeMac = host: config.site.hosts.${host}.interfaces.${wakeInterface host}.hwaddr;

  schedulerRules =
    cmdscript: rules:
    toString (
      pkgs.writeText "upssched.conf" ''
        CMDSCRIPT ${cmdscript}
        PIPEFN /run/nut/upssched.pipe
        LOCKFN /run/nut/upssched.lock
        ${rules}
      ''
    );
  logger = "${pkgs.util-linux}/bin/logger";

  wakeCommand = pkgs.writeShellScriptBin "ups-wake-clients" (
    lib.concatMapStrings (host: ''
      if ${pkgs.busybox}/bin/ether-wake -b -i ${net} ${wakeMac host}; then
        ${logger} -s -t ups-wake-clients "sent magic packet to ${host} on ${net}"
      else
        ${logger} -s -p user.err -t ups-wake-clients "failed to send magic packet to ${host} on ${net}"
      fi
    '') wakeClients
  );
  serverCmd = pkgs.writeShellScript "ups-server-upssched-cmd" ''
    case "$1" in
      wake-clients) ${wakeCommand}/bin/ups-wake-clients ;;
    esac
  '';
  clientCmd = pkgs.writeShellScript "ups-client-upssched-cmd" ''
    case "$1" in
      onbatt-poweroff)
        ${logger} -t ups-client "on battery for ${toString minutes} minutes, powering off"
        ${config.systemd.package}/bin/systemctl poweroff
        ;;
    esac
  '';
in
{
  config = lib.mkMerge [
    (lib.mkIf (isServer || isClient) {
      sops.secrets.nutClientPassword.sopsFile = ../../configs/ups/nut-client.sops.yaml;
    })

    (lib.mkIf isServer {
      assertions = map (host: {
        assertion = wakeMac host != null;
        message = "site.ups: no hwaddr for ${host}'s ${wakeInterface host} in the site secrets";
      }) wakeClients;

      power.ups = {
        mode = "netserver";
        upsd.listen = [
          { address = "127.0.0.1"; }
          { address = serverAddress; }
        ];
        users.${clientUser} = {
          inherit passwordFile;
          upsmon = "secondary";
        };
        schedulerRules = schedulerRules serverCmd ''
          AT ONLINE * START-TIMER wake-clients 120
          AT ONBATT * CANCEL-TIMER wake-clients
        '';
      };
      systemd.services.upsd = {
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
      };
      networking.firewall.interfaces.${net}.allowedTCPPorts = [ 3493 ];
      environment.systemPackages = [ wakeCommand ];
    })

    (lib.mkIf isClient {
      power.ups = {
        enable = true;
        mode = "netclient";
        upsmon = {
          monitor.${cfg.name} = {
            system = "${cfg.name}@${serverAddress}";
            user = clientUser;
            inherit passwordFile;
            type = "secondary";
          };
          settings = {
            MINSUPPLIES = 1;
            RUN_AS_USER = "root";
            POWERDOWNFLAG = null;
          };
        };
      };
    })

    (lib.mkIf (isClient && minutes != null) {
      power.ups = {
        upsmon.settings.NOTIFYFLAG =
          map
            (event: [
              event
              "SYSLOG+WALL+EXEC"
            ])
            [
              "ONLINE"
              "ONBATT"
            ];
        schedulerRules = schedulerRules clientCmd ''
          AT ONBATT * START-TIMER onbatt-poweroff ${toString (minutes * 60)}
          AT ONLINE * CANCEL-TIMER onbatt-poweroff
        '';
      };

      systemd.network.links."10-${wakeInterface hostName}".linkConfig.WakeOnLan = "magic";
      assertions = [
        {
          assertion = config.systemd.network.links."10-${wakeInterface hostName}".matchConfig != { };
          message = "site.ups: ${hostName} needs a 10-${wakeInterface hostName} link file matching its NIC for Wake-on-LAN";
        }
      ];
    })
  ];
}

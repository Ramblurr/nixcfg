{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  replicaNames = [
    "debord"
    "dewey"
    "mali"
  ];
  inherit (import ./onepassword-connect-eval.nix { inherit inputs pkgs; })
    addresses
    virtualAddress
    user
    evaluate
    ;
  heartbeat = import ../scripts/onepassword-connect-heartbeat { inherit pkgs; };
  inherit (import ../configs/home-ops/onepassword-connect-tls.nix) certificate;
  configs = lib.genAttrs (replicaNames ++ [ "quine" ]) evaluate;
  enabledReplicas = lib.filter (name: configs.${name}.modules.services.onepassword-connect.enable) (
    builtins.attrNames configs
  );
  expectedPeers =
    name: lib.filter (address: address != addresses.${name}) (builtins.attrValues addresses);
  replicaIsCorrect =
    name:
    let
      cfg = configs.${name};
      instance = cfg.services.keepalived.vrrpInstances.onepassword-connect;
      check = cfg.services.keepalived.vrrpScripts.onepassword-connect-heartbeat;
    in
    instance.unicastSrcIp == addresses.${name}
    && instance.unicastPeers == expectedPeers name
    && map (ip: ip.addr) instance.virtualIps == [ virtualAddress ]
    && lib.hasInfix "ip saddr { ${lib.concatStringsSep ", " (expectedPeers name)} }" cfg.networking.firewall.extraInputRules
    &&
      cfg.services.tailscale.serve.services.op-connect.endpoints == {
        "tcp:443" = "https://${virtualAddress}:9443";
      }
    && check.script == "${lib.getExe heartbeat} ${certificate} 127.0.0.1 9443"
    && check.user == user.name
    && cfg.systemd.units."user@${toString user.uid}.service".overrideStrategy == "asDropin"
    && !cfg.systemd.services."user@${toString user.uid}".restartIfChanged;
in
assert enabledReplicas == replicaNames;
assert lib.all replicaIsCorrect replicaNames;
pkgs.runCommand "onepassword-connect-availability-evaluation" { } "touch $out"

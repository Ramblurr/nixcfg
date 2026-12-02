{ inputs, pkgs }:
let
  lib = inputs.nixpkgs.lib;
  evaluate =
    settings:
    (lib.evalModules {
      modules = [
        "${inputs.nixpkgs}/nixos/modules/misc/assertions.nix"
        ../modules/desktop/services/ha-mqtt
        {
          options = {
            networking.hostName = lib.mkOption { type = lib.types.str; };
            modules.users.primaryUser.username = lib.mkOption { type = lib.types.str; };
            modules.hardware.pipewire.enable = lib.mkOption { type = lib.types.bool; };
            services.pipewire.pulse.enable = lib.mkOption { type = lib.types.bool; };
            systemd.user.services = lib.mkOption { type = lib.types.attrsOf lib.types.anything; };
          };
          config = {
            _module.args.pkgs = pkgs;
            networking.hostName = "test-host";
            modules.users.primaryUser.username = "alice";
            modules.hardware.pipewire.enable = true;
            services.pipewire.pulse.enable = true;
            modules.desktop.services.ha-mqtt = settings;
          };
        }
      ];
    }).config;
  base = {
    enable = true;
    mqtt.passwordFile = "/run/secrets/mqtt-password";
    mqtt.username = "desktop";
  };
  enabled = evaluate base;
  disabled = evaluate { };
  tls = evaluate (
    base
    // {
      mqtt = base.mqtt // {
        tls.enable = true;
      };
    }
  );
  invalid =
    prefix:
    lib.any (a: !a.assertion && lib.hasInfix "topicPrefix" a.message)
      (evaluate (base // { topicPrefix = prefix; })).assertions;
  tools = import ./ha-mqtt-tools.nix { inherit pkgs; };
in
assert enabled.modules.desktop.services.ha-mqtt.topicPrefix == "ha-mqtt/test-host";
assert tls.modules.desktop.services.ha-mqtt.mqtt.port == 8883;
assert lib.all (a: a.assertion) enabled.assertions;
assert enabled.systemd.user.services.ha-mqtt.unitConfig.ConditionUser == "alice";
assert !(disabled.systemd.user.services ? ha-mqtt);
assert lib.all invalid [
  ""
  "prefix/"
  "prefix/+"
  "prefix/#"
];
pkgs.runCommand "ha-mqtt-tests"
  {
    nativeBuildInputs = [ tools ];
    HA_MQTT_BRIDGE = ../modules/desktop/services/ha-mqtt/bridge.clj;
  }
  ''
    export HOME="$TMPDIR"
    python3 ${./ha-mqtt.py} -v
    touch "$out"
  ''

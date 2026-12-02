{ pkgs }:
let
  heartbeat = import ../scripts/onepassword-connect-heartbeat { inherit pkgs; };
in
pkgs.runCommand "onepassword-connect-heartbeat"
  {
    nativeBuildInputs = [
      pkgs.openssl
      pkgs.python3
    ];
  }
  ''
    python ${./onepassword-connect-heartbeat.py} ${pkgs.lib.getExe heartbeat}
    touch "$out"
  ''

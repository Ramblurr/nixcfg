{ pkgs }:

let
  inherit (pkgs) lib;
  provisioner = pkgs.callPackage ../modules/services/hindsight-banks.nix { };
  banks = pkgs.writeText "hindsight-banks.json" (
    builtins.toJSON {
      main.config = import ../hosts/debord/hindsight-main-bank.nix { inherit lib; };
      mycroft-casey = import ../hosts/debord/hindsight-mycroft-bank.nix {
        inherit lib;
        member.id = "casey";
      };
      mycroft-viki = import ../hosts/debord/hindsight-mycroft-bank.nix {
        inherit lib;
        member.id = "viki";
      };
      "team notes".config.page_default_trigger.refresh_after_consolidation = false;
      "no policy".config.retain_mission = "Keep what the team decided.";
    }
  );
in
pkgs.runCommand "hindsight-banks-test" { nativeBuildInputs = [ pkgs.python3 ]; } ''
  python3 -I ${./hindsight-banks.py} ${pkgs.lib.getExe provisioner} ${banks}
  touch "$out"
''

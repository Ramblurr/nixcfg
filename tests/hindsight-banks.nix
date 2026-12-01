{ pkgs }:

let
  provisioner = pkgs.callPackage ../modules/services/hindsight-banks.nix { };
  banks = pkgs.writeText "hindsight-banks.json" (
    builtins.toJSON {
      main = {
        retain_extraction_mode = "concise";
        retain_default_strategy = "conversation";
        retain_strategies.conversation.retain_chunk_size = 12000;
        enable_observations = false;
        knowledge_page_default_trigger = {
          refresh_after_consolidation = false;
          refresh_cron = null;
        };
      };
      "team notes".retain_mission = "Keep what the team decided.";
    }
  );
in
pkgs.runCommand "hindsight-banks-test" { nativeBuildInputs = [ pkgs.python3 ]; } ''
  python3 -I ${./hindsight-banks.py} ${pkgs.lib.getExe provisioner} ${banks}
  touch "$out"
''

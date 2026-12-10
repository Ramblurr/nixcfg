{ pkgs }:
pkgs.runCommand "tower"
  {
    nativeBuildInputs = [
      pkgs.babashka
      pkgs.git
    ];
    TOWER = "${pkgs.tower}/bin/tower";
    OPENTUI_LIB_PATH = pkgs.tower.opentuiLibPath;
    LD_LIBRARY_PATH = pkgs.tower.nativeLibraryPath;
  }
  ''
    export HOME="$TMPDIR"
    bb --config /dev/null -e '
      (let [deps (-> (slurp "${../pkgs/tower/bb.edn}") clojure.edn/read-string :deps)]
        (doseq [lib (quote [ol/tendril ol/bramble ol/briar])]
          (let [dev (get-in deps [lib :git/sha])]
            (when-not (= dev "${pkgs.tower.brambleRev}")
              (println "bb.edn" lib "sha" dev "differs from package.nix" "${pkgs.tower.brambleRev}")
              (System/exit 1)))))'
    bb --config /dev/null --classpath ${../pkgs/tower/src}:${../pkgs/tower/test}:${pkgs.tower.deploySrc}/src:${pkgs.tower.brambleClasspath} -e "
      (require 'clojure.test 'nixcfg.tower.main-test 'nixcfg.tower.sources-test 'nixcfg.tower.derive-test 'nixcfg.tower.rules-test 'nixcfg.tower.events-test 'nixcfg.tower.service-test 'nixcfg.tower.view-test 'nixcfg.tower.tui-test)
      (let [r (clojure.test/run-tests 'nixcfg.tower.main-test 'nixcfg.tower.sources-test 'nixcfg.tower.derive-test 'nixcfg.tower.rules-test 'nixcfg.tower.events-test 'nixcfg.tower.service-test 'nixcfg.tower.view-test 'nixcfg.tower.tui-test)]
        (System/exit (if (and (zero? (:fail r)) (zero? (:error r))) 0 1)))"
    touch "$out"
  ''

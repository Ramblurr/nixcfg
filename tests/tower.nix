{ pkgs }:
pkgs.runCommand "tower"
  {
    nativeBuildInputs = [
      pkgs.babashka
      pkgs.git
    ];
    TOWER = "${pkgs.tower}/bin/tower";
  }
  ''
    export HOME="$TMPDIR"
    bb --config /dev/null -e '
      (let [dev (-> (slurp "${../pkgs/tower/bb.edn}") clojure.edn/read-string
                    (get-in [:deps (quote io.github.TimoKramer/charm.clj) :git/sha]))]
        (when-not (= dev "${pkgs.tower.charm.rev}")
          (println "bb.edn charm sha" dev "differs from package.nix" "${pkgs.tower.charm.rev}")
          (System/exit 1)))'
    bb --config /dev/null --classpath ${../pkgs/tower/src}:${../pkgs/tower/test}:${pkgs.tower.deploySrc}/src:${pkgs.tower.charm}/src -e "
      (require 'clojure.test 'nixcfg.tower.main-test 'nixcfg.tower.sources-test 'nixcfg.tower.derive-test 'nixcfg.tower.rules-test 'nixcfg.tower.events-test 'nixcfg.tower.service-test 'nixcfg.tower.view-test 'nixcfg.tower.tui-test)
      (let [r (clojure.test/run-tests 'nixcfg.tower.main-test 'nixcfg.tower.sources-test 'nixcfg.tower.derive-test 'nixcfg.tower.rules-test 'nixcfg.tower.events-test 'nixcfg.tower.service-test 'nixcfg.tower.view-test 'nixcfg.tower.tui-test)]
        (System/exit (if (and (zero? (:fail r)) (zero? (:error r))) 0 1)))"
    touch "$out"
  ''

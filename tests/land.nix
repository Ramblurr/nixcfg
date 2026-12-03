{ pkgs }:
pkgs.runCommand "land-cli"
  {
    nativeBuildInputs = [
      pkgs.babashka
      pkgs.git
      pkgs.util-linux
    ];
    LAND = "${pkgs.land}/bin/land";
  }
  ''
    export HOME="$TMPDIR"
    bb --config /dev/null --classpath ${../pkgs/land/src}:${../pkgs/land/test} -e "
      (require 'clojure.test 'nixcfg.land.main-test)
      (let [r (clojure.test/run-tests 'nixcfg.land.main-test)]
        (System/exit (if (and (zero? (:fail r)) (zero? (:error r))) 0 1)))"
    touch "$out"
  ''

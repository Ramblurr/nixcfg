{ pkgs }:
pkgs.runCommand "fleet-deploy-cli"
  {
    nativeBuildInputs = [
      pkgs.babashka
      pkgs.diffutils
      pkgs.git
      pkgs.gnused
      pkgs.util-linux
    ];
    DEPLOY = "${pkgs.fleet-deploy}/bin/deploy";
  }
  ''
    export HOME="$TMPDIR"
    bb --config /dev/null --classpath ${../pkgs/deploy/src}:${../pkgs/deploy/test} -e "
      (require 'clojure.test 'nixcfg.deploy.cli-test 'nixcfg.deploy.engine-test)
      (let [r (clojure.test/run-tests 'nixcfg.deploy.cli-test 'nixcfg.deploy.engine-test)]
        (System/exit (+ (:fail r) (:error r))))"
    touch "$out"
  ''

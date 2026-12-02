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
      (require 'clojure.test 'nixcfg.deploy.cli-test 'nixcfg.deploy.engine-test 'nixcfg.deploy.fake-world)
      (let [r    (clojure.test/run-tests 'nixcfg.deploy.cli-test 'nixcfg.deploy.engine-test)
            hits (nixcfg.deploy.fake-world/guard-hits)]
        (run! println hits)
        (System/exit (+ (:fail r) (:error r) (count hits))))"
    touch "$out"
  ''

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
      (require 'clojure.test 'nixcfg.deploy.cli-test 'nixcfg.deploy.engine-test 'nixcfg.deploy.human-test 'nixcfg.deploy.fake-world)
      (let [r    (clojure.test/run-tests 'nixcfg.deploy.cli-test 'nixcfg.deploy.engine-test 'nixcfg.deploy.human-test)
            _    (nixcfg.deploy.fake-world/end-all!)
            hits (nixcfg.deploy.fake-world/guard-hits)]
        (run! println hits)
        (System/exit (if (and (zero? (:fail r)) (zero? (:error r)) (empty? hits)) 0 1)))"
    touch "$out"
  ''

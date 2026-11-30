#!/usr/bin/env bb

;; t3code-desktop wraps t3code.desktop, so its version and hashes live in
;; pkgs/t3code/unwrapped.nix. This runs the t3code updater from the checkout.
(ns update-t3code-desktop
  (:require [babashka.process :refer [sh]]
            [clojure.string :as str]))

(defn -main [& _args]
  (let [root (-> (sh "git" "rev-parse" "--show-toplevel") :out str/trim)]
    (load-file (str root "/pkgs/t3code/update.bb"))
    ((resolve 'update/-main))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))

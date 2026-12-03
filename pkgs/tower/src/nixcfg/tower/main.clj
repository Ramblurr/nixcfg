(ns nixcfg.tower.main
  "The `tower` command: the fleet state service and its terminal dashboard."
  (:require
   [babashka.cli :as cli]))

(def version "0.1.0")

(def usage
  "Usage: tower [COMMAND] [OPTIONS]

Commands:
  serve     Poll the fleet's sources and push state to clients.
  record    Write one tick of raw source reads to a file.

Options:
  --version Print the version.
  --help    Print this help.")

(defn -main [& args]
  (let [{:keys [opts]} (cli/parse-args args {:coerce {:version :boolean :help :boolean}})]
    (cond
      (:version opts) (println "tower" version)
      :else           (println usage))))

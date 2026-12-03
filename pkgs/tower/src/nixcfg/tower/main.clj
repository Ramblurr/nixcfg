(ns nixcfg.tower.main
  "The `tower` command: the fleet state service and its terminal dashboard."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [nixcfg.tower.sources :as sources])
  (:import
   [java.time Instant]))

(def version "0.1.0")

(def usage
  "Usage: tower [COMMAND] [OPTIONS]

Commands:
  serve          Poll the fleet's sources and push state to clients.
  record FILE    Write one tick of raw source reads to FILE as JSON.

Options:
  --config FILE      Read settings from FILE (default ~/.config/tower/config.edn).
  --prometheus URL   Read boot times from the Prometheus at URL.
  --version          Print the version.
  --help             Print this help.")

(defn- env [k] (not-empty (System/getenv k)))

(defn defaults
  "Returns the settings tower uses when the config file and the options name none."
  []
  {:serve       "http://127.0.0.1:9090"
   :runner      "http://127.0.0.1:9091"
   :repo        (str (fs/path (fs/home) "nixcfg-private"))
   :public      (str (fs/path (fs/home) "nixcfg"))
   :prometheus  nil
   :runtime-dir (or (env "XDG_RUNTIME_DIR") (str "/run/user/" (env "UID")))
   :t3          "t3"})

(defn- config-file [opts]
  (or (:config opts)
      (str (fs/path (or (env "XDG_CONFIG_HOME") (fs/path (fs/home) ".config")) "tower" "config.edn"))))

(defn config
  "Returns the settings: the defaults, then the config file, then the options `opts`."
  [opts]
  (let [f (config-file opts)]
    (merge (defaults)
           (when (fs/exists? f) (edn/read-string (slurp f)))
           (select-keys opts [:serve :runner :repo :public :prometheus]))))

(defn- record! [file opts]
  (let [raw (sources/tick! {} (config opts) (Instant/now))]
    (spit file (str (json/generate-string raw {:pretty true}) "\n"))
    (println "recorded" file)))

(def ^:private spec
  {:version {:coerce :boolean} :help {:coerce :boolean}})

(defn -main [& args]
  (let [{:keys [opts args]} (cli/parse-args args {:spec spec})]
    (cond
      (:version opts)               (println "tower" version)
      (= ["record"] (butlast args)) (record! (last args) opts)
      :else                         (println usage))))

(ns nixcfg.tower.main
  "The `tower` command: the fleet state service and its terminal dashboard."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [nixcfg.tower.service :as service]
   [nixcfg.tower.sources :as sources]
   [nixcfg.tower.tui :as tui])
  (:import
   [java.time Instant]))

(def version "0.2.0")

(def usage
  "Usage: tower [COMMAND] [OPTIONS]

Commands:
  tui            The dashboard. This is the default, with no command.
  serve          Poll the fleet's sources and push state to clients.
  record FILE    Write one tick of raw source reads to FILE as JSON.

Options:
  --port N           The service on 127.0.0.1:N (default 9092): serve binds it, the dashboard dials it.
  --repo DIR         The private checkout (default ~/nixcfg-private).
  --public DIR       The public checkout (default ~/nixcfg).
  --prometheus URL   Read boot times from the Prometheus at URL.
  --fake FILE        Replay the scenario in FILE instead of reading the sources.
  --state-dir DIR    Keep events and marks in DIR (default $XDG_STATE_HOME/tower).
  --config FILE      Read settings from FILE (default ~/.config/tower/config.edn).
  --version          Print the version.
  --help             Print this help.")

(defn- env [k] (not-empty (System/getenv k)))

(defn- xdg [var & default] (or (env var) (str (apply fs/path (fs/home) default))))

(defn defaults
  "Returns the settings tower uses when the config file and the options name none."
  []
  {:port               9092
   :serve              "http://127.0.0.1:9090"
   :runner             "http://127.0.0.1:9091"
   :repo               (str (fs/path (fs/home) "nixcfg-private"))
   :public             (str (fs/path (fs/home) "nixcfg"))
   :prometheus         nil
   :runtime-dir        (or (env "XDG_RUNTIME_DIR") (str "/run/user/" (env "UID")))
   :state-dir          (str (fs/path (xdg "XDG_STATE_HOME" ".local" "state") "tower"))
   :t3                 "t3"
   :nixbot-cli         "nixbot-cli"
   :poll               "2s"
   :agent-failure-wait "30m"})

(defn seconds
  "Returns duration text such as `2s`, `30m` or `24h` in seconds."
  [text]
  (let [[_ n unit] (re-matches #"(\d+)([smhd])" (str text))]
    (when-not n (throw (ex-info (str "not a duration: " text " (use 2s, 30m, 24h)") {})))
    (* (parse-long n) ({"s" 1 "m" 60 "h" 3600 "d" 86400} unit))))

(defn- config-file [opts]
  (or (:config opts) (str (fs/path (xdg "XDG_CONFIG_HOME" ".config") "tower" "config.edn"))))

(defn config
  "Returns the settings: the defaults, then the config file, then the options `opts`."
  [opts]
  (let [f (config-file opts)]
    (merge (defaults)
           (when (fs/exists? f) (edn/read-string (slurp f)))
           (select-keys opts [:port :serve :runner :repo :public :prometheus :state-dir]))))

(defn- record! [file opts]
  (let [raw (sources/tick! {} (config opts) (Instant/now))]
    (spit file (str (json/generate-string raw {:pretty true}) "\n"))
    (println "recorded" file)))

(defn- tui! [opts]
  (let [c (config opts)]
    (tui/run! {:url (str "http://127.0.0.1:" (:port c)) :config c})
    (System/exit 0)))

(defn- serve! [opts]
  (let [c (config opts)]
    (service/start! {:port         (:port c)
                     :state-dir    (:state-dir c)
                     :poll-seconds (seconds (:poll c))
                     :opts         {:agent-failure-wait (seconds (:agent-failure-wait c))}
                     :read-raw     (if-let [f (:fake opts)] (service/fake-reader f) (service/live-reader c))})
    @(promise)))

(def ^:private spec
  {:version {:coerce :boolean} :help {:coerce :boolean} :port {:coerce :long}})

(defn -main [& args]
  (let [{:keys [opts args]} (cli/parse-args args {:spec spec})]
    (cond
      (:help opts)                        (println usage)
      (:version opts)                     (println "tower" version)
      (or (empty? args) (= ["tui"] args)) (tui! opts)
      (= ["serve"] args)                  (serve! opts)
      (= ["record"] (butlast args))       (record! (last args) opts)
      :else                               (do (binding [*out* *err*] (println usage))
                                              (System/exit 2)))))

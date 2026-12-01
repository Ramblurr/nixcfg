(ns fleet-explorer.main
  "Command line entry point: reads the fleet JSON and writes the explorer page."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.string :as str]
   [fleet-explorer.model :as model]
   [fleet-explorer.page :as page])
  (:import
   [java.util Base64]))

(def cli-spec
  {:docs   {:ref  "<dir>"
            :desc "Directory with services/<name>.md and hosts/<name>.md pages to link"}
   :assets {:ref  "<dir>"
            :desc "Directory with style.css, datastar.js and font.woff2 (default: $FLEET_EXPLORER_ASSETS)"}
   :help   {:alias  :h
            :coerce :boolean
            :desc   "Show this help"}})

(defn- usage []
  (str "Usage: fleet-explorer [OPTIONS] <fleet.json> <out.html>\n\n"
       "Write one self-contained HTML page over the fleet data from\n"
       "`nix eval --json .#fleet`.\n\n"
       "Options:\n"
       (cli/format-opts {:spec cli-spec :order [:docs :assets :help]})
       "\n"))

(defn- page-names [dir]
  (if (and dir (fs/directory? dir))
    (set (map #(str/replace (fs/file-name %) #"\.md$" "") (fs/glob dir "*.md")))
    #{}))

(defn- assets [dir]
  {:css      (slurp (fs/file dir "style.css"))
   :datastar (slurp (fs/file dir "datastar.js"))
   :font     (.encodeToString (Base64/getEncoder) (fs/read-all-bytes (fs/file dir "font.woff2")))})

(defn- fail [msg]
  (binding [*out* *err*]
    (println (str "fleet-explorer: " msg))
    (println (usage)))
  (System/exit 2))

(defn -main [& args]
  (let [{:keys [opts args]} (cli/parse-args args {:spec     cli-spec
                                                  :restrict true
                                                  :error-fn (fn [{:keys [msg]}] (fail msg))})
        [in out]            args
        assets-dir          (or (:assets opts) (System/getenv "FLEET_EXPLORER_ASSETS"))
        docs                (:docs opts)]
    (cond
      (:help opts)          (println (usage))
      (not= 2 (count args)) (fail "expected <fleet.json> and <out.html>")
      (nil? assets-dir)     (fail "no assets directory; pass --assets or set FLEET_EXPLORER_ASSETS")
      :else
      (let [fleet (json/parse-string (slurp in) true)
            m     (model/fleet->model fleet {"services" (page-names (some-> docs (fs/path "services")))
                                             "hosts"    (page-names (some-> docs (fs/path "hosts")))})]
        (spit out (page/render m (assets assets-dir) (some-> docs fs/absolutize str)))
        (println (str "Wrote " out ": " (count (:machines m)) " machines, " (count (:services m))
                      " services, " (count (:networks m)) " networks, " (count (:switches m)) " switches"))))))

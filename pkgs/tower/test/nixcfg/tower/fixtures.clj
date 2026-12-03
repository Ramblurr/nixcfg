(ns nixcfg.tower.fixtures
  "Loads the raw reads `tower record` wrote."
  (:require
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.java.io :as io]))

(defn snapshot
  "Returns the recorded raw reads `name` from test/snapshots."
  [name]
  (json/parse-string (slurp (io/resource (str "snapshots/" name ".json"))) true))

(defn snapshot-files
  "Returns every recorded snapshot file."
  []
  (fs/glob (fs/parent (fs/path (io/resource "snapshots/calm.json"))) "*.json"))

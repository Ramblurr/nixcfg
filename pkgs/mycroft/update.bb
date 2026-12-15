#!/usr/bin/env bb

(ns update
  (:require [babashka.process :refer [shell sh]]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def self "pkgs/mycroft/source.nix")
(def repo "https://git.outskirtslabs.com/ramblurr/mycroft.git")

(defn- main-rev []
  (let [out (:out (sh "git" "ls-remote" repo "refs/heads/main"))
        rev (first (str/split (str/trim out) #"\s+"))]
    (when (str/blank? rev)
      (throw (ex-info "Could not read the mycroft main branch" {:repo repo})))
    rev))

(defn- prefetch-hash [rev]
  (let [res  (sh "nix" "flake" "prefetch" "--json" (str "git+" repo "?rev=" rev))
        hash (:hash (json/parse-string (:out res) true))]
    (when (str/blank? hash)
      (throw (ex-info "nix flake prefetch returned no hash" {:rev rev :err (:err res)})))
    hash))

(defn- set-binding! [name value]
  (shell "ast-grep" "run"
         "--pattern" (str "{" name " = $VALUE;}")
         "--selector" "binding"
         "--rewrite" (str name " = \"" value "\";")
         "--update-all"
         self))

(defn -main
  "Pins mycroft to `rev`, or to the remote main branch when no rev is given."
  [& [rev]]
  (let [rev  (or rev (main-rev))
        _    (println (str "Pinning mycroft to " rev))
        hash (prefetch-hash rev)]
    (println (str "  Hash: " hash))
    (set-binding! "rev" rev)
    (set-binding! "hash" hash)
    (println "Done!")))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))

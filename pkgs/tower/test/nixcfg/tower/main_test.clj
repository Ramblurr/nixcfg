(ns nixcfg.tower.main-test
  (:require
   [babashka.process :as p]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.main :as main]))

(deftest prints-its-version
  (let [tower (System/getenv "TOWER")]
    (is (= (str "tower " main/version)
           (str/trim (:out (p/shell {:out :string} tower "--version")))))))

(defn- run-tower [& args]
  (let [proc (apply p/process {:out :string :err :string :in ""} (System/getenv "TOWER") args)
        res  (deref proc 10000 nil)]
    (when-not res (p/destroy-tree proc))
    res))

(deftest help-prints-the-usage-and-exits
  (let [{:keys [exit out]} (run-tower "--help")]
    (is (= [0 true] [exit (str/starts-with? (str out) "Usage: tower")]))))

(deftest an-unknown-command-prints-the-usage-to-stderr-and-fails
  (let [{:keys [exit err]} (run-tower "nonsense")]
    (is (= [2 true] [exit (str/starts-with? (str err) "Usage: tower")]))))

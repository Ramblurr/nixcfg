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

(ns fleet-explorer.page-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [fleet-explorer.model :as model]
   [fleet-explorer.page :as page]))

(def m (model/fleet->model (json/parse-string (slurp "test/fleet.json") true)
                           {"services" #{"caddy"} "hosts" #{}}))

(def html (page/render m {:css "" :datastar "" :font ""} "/docs"))

(defn- entities []
  (concat (vals (:machines m)) (vals (:networks m)) (vals (:switches m)) (vals (:services m))))

(defn- quoted [sel]
  (str/replace (json/generate-string sel) "\"" "&quot;"))

(deftest every-entity-has-a-panel-and-a-link-to-it
  (doseq [{sel :sel} (entities)]
    (is (str/includes? html (str "data-show=\"$sel === " (quoted sel) "\"")) (str sel " panel"))
    (is (str/includes? html (str "data-on:click=\"$sel = " (quoted sel) "\"")) (str sel " link"))))

(deftest dom-ids-are-unique-when-names-differ-only-in-case-and-punctuation
  (testing "the fixture has two services that slug to the same text"
    (is (contains? (:services m) "Matrix Synapse"))
    (is (contains? (:services m) "matrix-synapse")))
  (let [ids (map second (re-seq #" id=\"([^\"]+)\"" html))]
    (is (= [] (for [[id n] (frequencies ids) :when (< 1 n)] id)))))

(deftest every-panel-is-labelled-by-its-own-heading
  (let [panels (re-seq #"<section aria-labelledby=\"([^\"]+)\" class=\"detail\"[^>]*><h2 id=\"([^\"]+)\"" html)]
    (is (= (count (entities)) (count panels)))
    (doseq [[_ labelled-by heading] panels]
      (is (= labelled-by heading)))))

(deftest long-service-lists-fold-behind-show-all
  (is (str/includes? html "show all 18")))

(deftest docs-link-into-the-docs-root
  (is (str/includes? html "href=\"file:///docs/services/caddy.md\"")))

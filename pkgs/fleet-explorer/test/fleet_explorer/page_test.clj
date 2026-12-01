(ns fleet-explorer.page-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [fleet-explorer.model :as model]
   [fleet-explorer.page :as page]))

(def m (model/fleet->model (json/parse-string (slurp "test/fleet.json") true)
                           {"services" #{"caddy"} "hosts" #{}}))

(def html (page/render m {:css "" :datastar "" :font ""} "/docs"))

(defn- entities []
  (concat (vals (:machines m)) (vals (:networks m)) (vals (:switches m)) (vals (:services m))))

(deftest every-entity-has-a-panel-and-a-link-to-it
  (doseq [{sel :sel} (entities)
          :let [quoted (str/replace (json/generate-string sel) "\"" "&quot;")]]
    (is (str/includes? html (str "data-show=\"$sel === " quoted "\"")) (str sel " panel"))
    (is (str/includes? html (str "data-on:click=\"$sel = " quoted "\"")) (str sel " link"))))

(deftest long-service-lists-fold-behind-show-all
  (is (str/includes? html "show all 18")))

(deftest docs-link-into-the-docs-root
  (is (str/includes? html "href=\"file:///docs/services/caddy.md\"")))

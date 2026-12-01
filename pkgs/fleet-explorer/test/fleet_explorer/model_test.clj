(ns fleet-explorer.model-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [fleet-explorer.model :as model]))

(def fleet (json/parse-string (slurp "test/fleet.json") true))

(def docs {"services" #{"moot-lan-fronts" "caddy"} "hosts" #{"box"}})

(def m (model/fleet->model fleet docs))

(deftest networks-take-nix-topology-colors-in-name-order
  (is (= {"guest" "#f1cf8a" "lan0" "#70a5eb" "prim" "#9dd68d" "svc" "#5fe1ff"}
         (update-vals (:networks m) :color))))

(deftest tagged-networks-sort-by-vlan-before-the-untagged-one
  (is (= ["guest" "prim" "svc" "lan0"] (:net-order m))))

(deftest network-members-resolve-site-hostnames-to-machines
  (testing "laptop is on prim by its site hostname; the printer is another device"
    (is (= [{:machine "box" :ipv4s ["10.0.4.2"]}
            {:machine "laptop" :ipv4s ["10.0.4.9"]}
            {:machine "router" :ipv4s ["10.0.4.1"]}]
           (get-in m [:networks "prim" :members])))
    (is (= [{:name "printer" :ipv4s ["10.0.4.50"]}]
           (get-in m [:networks "prim" :devices])))
    (is (= [{:net "prim" :ipv4s ["10.0.4.9"]}]
           (get-in m [:machines "laptop" :nets])))))

(deftest guests-belong-to-their-host
  (is (= ["ct-b" "vm-a"] (get-in m [:machines "box" :guests])))
  (is (= "box" (get-in m [:machines "vm-a" :parent])))
  (is (= "guest:vm-a" (get-in m [:machines "vm-a" :sel]))))

(deftest switches-list-ports-in-number-order-and-the-ports-they-plug-into
  (is (= ["1" "2" "10" "24"] (mapv :port (get-in m [:switches "core" :ports]))))
  (is (= [["core" "24"]] (mapv (juxt :switch :port) (get-in m [:switches "desk" :uplinks]))))
  (is (= [["desk" "4"]] (mapv (juxt :switch :port) (get-in m [:machines "laptop" :links])))))

(deftest services-collect-every-machine-and-origin
  (let [caddy (get-in m [:services "Caddy"])]
    (is (= [{:machine "box" :origin :stock} {:machine "vm-a" :origin :stock}] (:on caddy)))
    (is (= "services/caddy.md" (:doc caddy))))
  (is (= "services/moot-lan-fronts.md" (get-in m [:services "mootLanFronts" :doc])))
  (is (nil? (get-in m [:services "webapp" :doc]))))

(deftest device-sel-knows-machines-and-switches-only
  (is (= "host:laptop" (model/device-sel m "laptop")))
  (is (= "switch:desk" (model/device-sel m "desk")))
  (is (nil? (model/device-sel m "printer"))))

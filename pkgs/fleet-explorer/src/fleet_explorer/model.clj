(ns fleet-explorer.model
  "Turns the fleet data (`nix eval --json .#fleet`) into the explorer model.

  The model has four indexes, each keyed by id: `:machines` (hosts and
  guests), `:networks`, `:switches` and `:services`. Every entity has a `:sel`,
  the typed selection key that opens its panel: `host:<id>`, `guest:<id>`,
  `net:<id>`, `switch:<id>` or `service:<name>`."
  (:require
   [clojure.string :as str]))

(def palette
  "The solid network colors of nix-topology, in its order (options/networks.nix)."
  ["#f1cf8a" "#70a5eb" "#9dd68d" "#5fe1ff" "#e05f65"
   "#f9a872" "#78dba9" "#9378de" "#c68aee" "#f5a6b8"])

(defn- slug
  "Returns `s` in lower case with each run of other characters as one hyphen."
  [s]
  (-> (str/lower-case s)
      (str/replace #"[^a-z0-9]+" "-")
      (str/replace #"^-|-$" "")))

(defn- by-name [k]
  (fn [x] (str/lower-case (k x))))

(defn- port-order [port]
  (or (parse-long (:port port)) Long/MAX_VALUE))

(defn- networks
  "Site networks with color, fleet members and other devices. `machine-of`
  maps a site name to a machine id."
  [fleet machine-of]
  (let [ids    (sort (map name (keys (:networks fleet))))
        colors (zipmap ids (cycle palette))]
    (into {}
          (for [id ids
                :let [net   (get-in fleet [:networks (keyword id)])
                      named (for [[site-name ipv4s] (:addresses net)]
                              {:name  (name site-name)
                               :ipv4s (vec ipv4s)})
                      split (group-by (comp some? machine-of :name) named)]]
            [id {:id      id
                 :sel     (str "net:" id)
                 :vlan    (:vlan net)
                 :cidr    (:subnet4 net)
                 :domain  (:domainName net)
                 :color   (colors id)
                 :members (->> (get split true)
                               (map (fn [m] {:machine (machine-of (:name m)) :ipv4s (:ipv4s m)}))
                               (sort-by :machine)
                               vec)
                 :devices (vec (sort-by (by-name :name) (get split false)))}]))))

(defn- net-order
  "Tagged networks by VLAN, then the untagged network."
  [nets]
  (sort-by (juxt (comp nil? :vlan) :vlan :id) nets))

(defn- cable-ports
  "Every cabled switch port, with the switch it is on."
  [fleet]
  (for [[switch-id switch] (:cabling fleet)
        [n port]           (:ports switch)]
    {:switch    (name switch-id)
     :port      (name n)
     :machine   (:machine port)
     :interface (:interface port)
     :native    (:native port)
     :tagged    (:tagged port)
     :speed     (:speed port)}))

(defn- services-of [fleet id]
  (let [{:keys [modules stock]} (get-in fleet [:services (keyword id)])]
    (->> (concat (map (fn [s] {:name s :origin :module}) modules)
                 (map (fn [s] {:name s :origin :stock}) stock))
         (sort-by (by-name :name))
         vec)))

(defn- machine
  [fleet kind id entry purpose type]
  {:id       id
   :kind     kind
   :sel      (str (name kind) ":" id)
   :parent   (:host entry)
   :purpose  (or purpose "")
   :role     (or (:role entry) (name kind))
   :os       (or (:os entry) "")
   :type     type
   :hardware (str/join ", " (remove nil? [(:board entry) (:cpu entry) (:gpu entry)]))
   :ram-mib  (:ramMiB entry)
   :managed  (boolean (:managed entry))
   :address  (:address entry)
   :services (services-of fleet id)})

(defn- machines [fleet]
  (let [hosts  (for [[id host] (:hosts fleet)
                     :let [id (name id)]]
                 (machine fleet :host id host (:purpose host) (if (:isRpi host) "raspberry pi" "metal")))
        guests (for [guest (:guests fleet)]
                 (machine fleet :guest (:name guest) guest (:purpose guest) (:type guest)))
        hosted (group-by :parent guests)]
    (into {}
          (map (fn [m] [(:id m) (assoc m :guests (mapv :id (sort-by :id (get hosted (:id m)))))]))
          (concat hosts guests))))

(defn- site-names
  "Site name -> machine id: each machine's own name and its site hostname."
  [fleet]
  (into {}
        (concat (for [[id host] (:hosts fleet)]
                  [(or (:siteHostname host) (name id)) (name id)])
                (for [[id _] (:hosts fleet)] [(name id) (name id)])
                (for [guest (:guests fleet)] [(:name guest) (:name guest)]))))

(defn- doc-for
  "The docs page for a service or host name, as a path under the docs root."
  [docs dir candidates]
  (some (fn [c] (when (contains? (get docs dir) c) (str dir "/" c ".md")))
        (distinct candidates)))

(defn- service-docs [docs service-name]
  (doc-for docs "services"
           [service-name
            (slug service-name)
            (slug (str/replace service-name #"(?<!^)([A-Z])" "-$1"))]))

(defn- services [machines docs]
  (->> (for [m       (vals machines)
             service (:services m)]
         (assoc service :machine (:id m)))
       (group-by :name)
       (map (fn [[service-name on]]
              [service-name {:key     service-name
                             :name    service-name
                             :sel     (str "service:" service-name)
                             :origins (into (sorted-set) (map :origin) on)
                             :on      (vec (sort-by :machine (map #(select-keys % [:machine :origin]) on)))
                             :doc     (service-docs docs service-name)}]))
       (into {})))

(defn- switches
  "Switches and access points with their ports, sorted, and the ports of
  other switches they plug into."
  [fleet ports]
  (let [on (group-by :switch ports)]
    (into {}
          (for [[id switch] (:cabling fleet)
                :let [id (name id)]]
            [id {:id      id
                 :sel     (str "switch:" id)
                 :model   (:model switch)
                 :ports   (vec (sort-by port-order (get on id)))
                 :uplinks (vec (filter #(= id (:machine %)) ports))}]))))

(defn fleet->model
  "Returns the explorer model of `fleet`, the parsed fleet JSON with keyword
  keys. `docs` maps `\"services\"` and `\"hosts\"` to the sets of page names
  that exist under the docs root."
  [fleet docs]
  (let [machine-of (site-names fleet)
        nets       (networks fleet machine-of)
        ports      (cable-ports fleet)
        machines   (machines fleet)
        nets-of    (fn [id]
                     (vec (for [net   (net-order (vals nets))
                                :let  [member (some #(when (= id (:machine %)) %) (:members net))]
                                :when member]
                            {:net (:id net) :ipv4s (:ipv4s member)})))
        links-of   (group-by :machine ports)
        machines   (update-vals machines
                                (fn [m]
                                  (assoc m
                                         :nets  (nets-of (:id m))
                                         :links (vec (get links-of (:id m)))
                                         :doc   (doc-for docs "hosts" [(:id m)]))))
        switches   (switches fleet ports)]
    {:machines machines
     :networks nets
     :net-order (mapv :id (net-order (vals nets)))
     :switches switches
     :services (services machines docs)}))

(defn device-sel
  "The selection key of the device named `device-name`, or nil when the fleet
  does not know it."
  [model device-name]
  (or (get-in model [:machines device-name :sel])
      (get-in model [:switches device-name :sel])))

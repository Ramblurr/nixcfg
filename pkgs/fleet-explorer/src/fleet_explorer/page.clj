(ns fleet-explorer.page
  "Renders the explorer model as one HTML page.

  The page is static HTML. Datastar signals hold only the view state: `$sel`
  (the typed selection key of the open panel), `$q` (search), `$tab`, and the
  `$open` and `$more` fold maps. Every name sets `$sel`; the panel shows the
  section whose key matches."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [fleet-explorer.model :as model]
   [hiccup2.core :as h]))

(def fold-at
  "Items shown before a show-all toggle."
  12)

(def fold-over
  "Lists longer than this fold."
  16)

(def origin-label
  {:module "our module"
   :stock  "stock NixOS"})

(def ^:dynamic *model* nil)

(defn- js
  "A JS literal of `x`."
  [x]
  (json/generate-string x))

(defn- ident
  "`s` as a signal path segment."
  [s]
  (str/replace s #"\W" "_"))

(defn- machine [id] (get-in *model* [:machines id]))

(defn- net [id] (get-in *model* [:networks id]))

(defn- color [net-id] (:color (net net-id)))

(defn- ram
  "`mib` in GiB when it is whole GiB, else in MiB."
  [mib]
  (if (zero? (mod mib 1024))
    (str (quot mib 1024) " GiB")
    (str mib " MiB")))

(defn- speed [mbit]
  (cond
    (nil? mbit)             "down"
    (zero? (mod mbit 1000)) (str (quot mbit 1000) "G")
    :else                   (str mbit "M")))

(defn- vlan [n]
  (if (:vlan n) (str "VLAN " (:vlan n)) "untagged"))

(defn- go
  "A button that opens the panel of `sel`, marked while that panel is open."
  ([sel inner] (go sel inner {}))
  ([sel inner attrs]
   [:button (merge {:type                   "button"
                    :class                  "link"
                    :data-on:click          (str "$sel = " (js sel))
                    :data-attr:aria-current (str "$sel === " (js sel) " ? 'true' : 'false'")}
                   attrs)
    inner]))

(defn- net-go
  ([net-id] (net-go net-id net-id {}))
  ([net-id inner] (net-go net-id inner {}))
  ([net-id inner attrs]
   (go (str "net:" net-id) inner
       (merge {:class "link net" :style (str "--net:" (color net-id))} attrs))))

(defn- machine-go
  ([id] (machine-go id id))
  ([id inner] (go (:sel (machine id)) inner)))

(defn- service-go
  ([service-name] (service-go service-name service-name {}))
  ([service-name inner attrs] (go (str "service:" service-name) inner attrs)))

(defn- device-go
  "A link to the machine or switch named `device-name`, or plain text."
  [device-name]
  (if-let [sel (model/device-sel *model* device-name)]
    (go sel device-name)
    [:span.device device-name]))

(defn- port-go
  "A link to switch port `p`: `switch/port`."
  [p]
  (go (str "switch:" (:switch p)) (str (:switch p) "/" (:port p))))

(defn- doc-link [docs-root path]
  (if path
    [:a {:href (str "file://" docs-root "/" path)} (str "docs/" path)]
    [:span.muted "no docs page"]))

(defn- hay
  "Lower-case search text of a machine, with its guests when `deep?`."
  ([id] (hay id true))
  ([id deep?]
   (let [m (machine id)]
     (->> (concat [(:id m) (:purpose m) (:os m) (:type m) (:role m) (:hardware m) (:parent m)
                   (get-in m [:address :ipv4])]
                  (mapcat (fn [n] (cons (:net n) (:ipv4s n))) (:nets m))
                  (map :switch (:links m))
                  (map :name (:services m))
                  (when deep? (map hay (:guests m))))
          (remove str/blank?)
          (str/join " ")
          str/lower-case))))

(defn- show-if [text]
  (str "!$ql || " (js text) ".includes($ql)"))

(defn- off-net
  "True while a network is selected that none of `ids` is on."
  [ids]
  (let [sels (sort (distinct (for [id ids n (:nets (machine id))] (str "net:" (:net n)))))]
    (str "$sel.startsWith('net:') && !" (js sels) ".includes($sel)")))

(defn- port-bay [m]
  (if (empty? (:nets m))
    [:div.bay.empty [:span.muted "no address"]]
    [:div.bay
     (for [{n :net ipv4s :ipv4s} (:nets m)
           :let [sel (str "net:" n)]]
       [:button.port.lit {:type          "button"
                          :style         (str "--net:" (color n))
                          :data-on:click (str "$sel = " (js sel))
                          :data-class:on (str "$sel === " (js sel))
                          :title         (str n ": " (str/join ", " ipv4s))
                          :aria-label    (str n " network")}
        [:i] [:b n]])]))

(defn- address [m]
  (if-let [{n :net ipv4 :ipv4} (:address m)]
    (list [:span.ip {:style (str "--net:" (color n))} ipv4]
          (net-go n (str "/" n) {:class "link net tag"}))
    [:span.muted "no address"]))

(defn- chip
  ([s] (chip s nil))
  ([s fold]
   (let [sel  (str "service:" (:name s))
         text (str/lower-case (:name s))]
     [:li (cond-> {:class          (str "chip " (name (:origin s)))
                   :data-class:hit (str "$ql && " (js text) ".includes($ql)")
                   :data-class:on  (str "$sel === " (js sel))}
            fold (assoc :style "display:none"
                        :data-show (str fold " || $sel === " (js sel)
                                        " || ($ql.length > 1 && " (js text) ".includes($ql))")))
      (service-go (:name s) (:name s) {:class "link svc"})])))

(defn- fold-toggle
  "The show-all button of a folded list whose fold signal is `flag`. `attrs`
  go on its list item."
  [flag total attrs]
  [:li.more attrs
   [:button {:type                    "button"
             :aria-expanded           "false"
             :data-attr:aria-expanded (str flag " ? 'true' : 'false'")
             :data-on:click           (str flag " = !" flag)}
    [:span {:data-text (str flag " ? 'show fewer' : 'show all " total "'")} (str "show all " total)]
    [:span.muted {:data-show (str "!" flag)} (str " (+" (- total fold-at) ")")]]])

(defn- chips [m]
  (let [services (:services m)
        flag     (str "$more." (ident (:id m)))]
    (when (seq services)
      (if (<= (count services) fold-over)
        [:ul.chips {:role "list"} (map chip services)]
        [:ul.chips {:role "list"}
         (map chip (take fold-at services))
         (map #(chip % flag) (drop fold-at services))
         (fold-toggle flag (count services) {})]))))

(defn- guest-slot [id]
  (let [m (machine id)]
    [:div {:class             (str "slot" (when (empty? (:services m)) " bare"))
           :data-class:hit    (str "$ql && " (js (hay id)) ".includes($ql)")
           :data-class:off    (off-net [id])
           :data-class:selected (str "$sel === " (js (:sel m)))}
     [:div.slot-id
      [:span.led]
      (machine-go id [:span.name id])
      [:span.kind (:type m)]
      [:span.addr (address m)]]
     (port-bay m)
     (chips m)]))

(defn- cables [m]
  (if (seq (:links m))
    (interpose " " (map port-go (:links m)))
    [:span.muted "none known"]))

(defn- host-card [id]
  (let [m       (machine id)
        k       (ident id)
        guests  (:guests m)
        inner   (str/join " " (concat (map hay guests)
                                      (map (comp str/lower-case :name) (:services m))))
        within  (concat [(:sel m)]
                        (for [g guests n (:nets (machine g))] (str "net:" (:net n)))
                        (for [x (cons id guests) s (:services (machine x))] (str "service:" (:name s)))
                        (map #(:sel (machine %)) guests))
        opened  (str "$open." k " || ($ql.length > 1 && " (js inner) ".includes($ql))")]
    [:article.unit {:data-show           (show-if (hay id))
                    :data-class:selected (str "$sel === " (js (:sel m)))
                    :data-class:off      (off-net (cons id guests))
                    :data-effect         (str (js (sort (distinct within))) ".includes($sel)"
                                              " && @peek(() => $open." k " = true)")}
     [:div.ear]
     [:div.face
      [:div.strip {:data-class:off (off-net [id])}
       [:header.unit-head
        [:button.fold {:type                    "button"
                       :aria-label              (str "Show guests and services of " id)
                       :data-on:click           (str "$open." k " = !$open." k)
                       :data-attr:aria-expanded (str opened " ? 'true' : 'false'")}]
        (go (:sel m) [:span.label id] {:class "link plate"})
        [:span.purpose (:purpose m)]]
       [:dl.facts
        [:div [:dt "role"] [:dd (:role m)]]
        [:div [:dt "addr"] [:dd (address m)]]
        [:div [:dt "os"] [:dd (:os m) (when (:ram-mib m) (str " · " (ram (:ram-mib m))))]]
        [:div [:dt "cable"] [:dd (cables m)]]
        [:div [:dt "guests"] [:dd.count (count guests)]]
        [:div [:dt "services"] [:dd.count (count (:services m))]]]
       (port-bay m)]
      [:div.body {:style "display:none" :data-show opened}
       (when (seq guests)
         [:div.bays [:h3 "guests"] (map guest-slot guests)])
       (if (seq (:services m))
         [:div.host-svcs [:h3 "services"] (chips m)]
         [:p.muted "no services"])]]
     [:div.ear]]))

(defn- hosts-tab []
  (->> (vals (:machines *model*))
       (filter #(= :host (:kind %)))
       (sort-by :id)
       (map (comp host-card :id))))

(defn- lane-hay
  "Lower-case search text of network `n` itself, without its members."
  [n]
  (str/lower-case (str/join " " [(:id n) (vlan n) (:cidr n) (:domain n)])))

(defn- jack [n member]
  (let [m (machine (:machine member))]
    [:li {:class     (str "jack " (name (:kind m)))
          :data-show (show-if (str (lane-hay n) "\n" (hay (:id m) false)))}
     (machine-go (:id m)
                 (list (when (:parent m) [:span.parent (str (:parent m) "/")])
                       [:span.name (:id m)]
                       [:span.addr (first (:ipv4s member))]))]))

(defn- device-jack
  ([n d] (device-jack n d nil))
  ([n d fold]
   (let [text (str (lane-hay n) "\n" (str/lower-case (str (:name d) " " (str/join " " (:ipv4s d)))))]
     [:li (cond-> {:class "jack device" :data-show (show-if text)}
            fold (assoc :style "display:none"
                        :data-show (str "(" fold " || ($ql.length > 1 && " (js text) ".includes($ql))) && ("
                                        (show-if text) ")")))
      (go (or (model/device-sel *model* (:name d)) (:sel n))
          (list [:span.name (:name d)] [:span.addr (first (:ipv4s d))])
          {:class "link device"})])))

(defn- net-hay [n]
  (str/lower-case
   (str/join " " (concat [(lane-hay n)]
                         (map #(hay (:machine %) false) (:members n))
                         (mapcat #(cons (:name %) (:ipv4s %)) (:devices n))))))

(defn- devices-list [n]
  (let [devices (:devices n)
        flag    (str "$more.net_" (ident (:id n)))]
    (when (seq devices)
      [:ul.cable.devices {:role "list" :aria-label (str "Other devices on " (:id n))}
       (if (<= (count devices) fold-over)
         (map #(device-jack n %) devices)
         (list (map #(device-jack n %) (take fold-at devices))
               (map #(device-jack n % flag) (drop fold-at devices))
               (fold-toggle flag (count devices) {:data-show "$ql.length < 2"})))])))

(defn- lane-head [n]
  (go (:sel n)
      (list [:span.swatch] [:span.lane-name (:id n)]
            [:span.cidr (str (vlan n) " · " (:cidr n))])
      {:class "link lane-btn"}))

(defn- lane [n]
  [:section.lane {:style               (str "--net:" (:color n))
                  :data-show           (show-if (net-hay n))
                  :data-class:selected (str "$sel === " (js (:sel n)))}
   [:h2.lane-head (lane-head n)
    [:span.muted (str (count (:members n)) " machines, " (count (:devices n)) " other devices")]]
   [:ul.cable {:role "list"} (map #(jack n %) (:members n))]
   (devices-list n)])

(defn- stub [n]
  (let [member (first (:members n))]
    [:li.stub {:style               (str "--net:" (:color n))
               :data-show           (show-if (net-hay n))
               :data-class:selected (str "$sel === " (js (:sel n)))}
     (lane-head n)
     (go (:sel (machine (:machine member)))
         (list [:span.name (:machine member)] [:span.addr (first (:ipv4s member))])
         {:class "link member"})]))

(defn- networks-tab []
  (let [nets   (map net (:net-order *model*))
        single (filter #(and (= 1 (count (:members %))) (empty? (:devices %))) nets)
        wide   (remove (set single) nets)]
    (list (map lane wide)
          (when (seq single)
            [:section.lane.stubs {:data-show (show-if (str/join " " (map net-hay single)))}
             [:h2.lane-head [:span.lane-name "one machine"]
              [:span.muted (str (count single) " networks")]]
             [:ul.stub-row {:role "list"} (map stub single)]]))))

(defn- port-light
  "The highlight expression of switch port `p`: lit for its native network,
  carrying for a tagged trunk, and for the machine plugged into it."
  [p]
  (let [native (str "net:" (:native p))]
    {:data-class:on    (str "$sel === " (js native)
                            (when-let [sel (model/device-sel *model* (:machine p))]
                              (str " || $sel === " (js sel))))
     :data-class:carry (if (:tagged p)
                         (str "$sel.startsWith('net:') && $sel !== " (js native))
                         "false")}))

(defn- socket [sw p]
  (let [target (or (model/device-sel *model* (:machine p)) (:sel sw))]
    [:li (merge {:class (str "socket" (when (:tagged p) " tagged") (when (:speed p) " up"))
                 :style (str "--net:" (color (:native p)))}
                (port-light p))
     [:button.jack-btn {:type          "button"
                        :data-on:click (str "$sel = " (js target))
                        :title         (str "port " (:port p) ": " (:machine p)
                                            (when (:interface p) (str " " (:interface p))))
                        :aria-label    (str (:switch p) " port " (:port p) ", " (:machine p))}
      [:b (:port p)] [:i]]
     [:span.plug (device-go (:machine p))]
     [:span.mode (net-go (:native p) (:native p) {:class "link net tag"})
      (when (:tagged p) [:span.muted " +tagged"])]]))

(defn- switch-hay [sw]
  (str/lower-case
   (str/join " " (concat [(:id sw) (:model sw)]
                         (mapcat (juxt :machine :interface :native) (:ports sw))))))

(defn- switch-unit [sw]
  [:article.unit.switch {:data-show           (show-if (switch-hay sw))
                         :data-class:selected (str "$sel === " (js (:sel sw)))}
   [:div.ear]
   [:div.face
    [:header.unit-head
     (go (:sel sw) [:span.label (:id sw)] {:class "link plate"})
     [:span.purpose (:model sw)]
     [:span.muted (str (count (:ports sw)) " cabled ports")]
     (when (seq (:uplinks sw))
       [:span.uplink "plugged into " (interpose " " (map port-go (:uplinks sw)))])]
    (when (seq (:ports sw))
      [:ul.sockets {:role "list"} (map #(socket sw %) (:ports sw))])]
   [:div.ear]])

(defn- cabling-tab []
  (map switch-unit (sort-by :id (vals (:switches *model*)))))

(defn- panel-id
  "The DOM id of the heading of the panel of `sel`. Letters, digits and
  hyphens of the name stay; each other character becomes `_<hex>_`, so
  distinct selections never share an id."
  [sel]
  (let [[kind entity] (str/split sel #":" 2)]
    (str "d-" kind "-"
         (str/replace entity #"[^A-Za-z0-9-]" #(format "_%x_" (.codePointAt ^String % 0))))))

(defn- panel [sel title kind body]
  (let [id (panel-id sel)]
    [:section.detail {:style "display:none" :data-show (str "$sel === " (js sel)) :aria-labelledby id}
     [:h2 {:id id :tabindex "-1"} [:span.label title] " " [:span.muted kind]]
     body]))

(defn- facts [rows]
  [:dl.facts (for [[k v] rows] [:div [:dt k] [:dd v]])])

(defn- origin-tag [o]
  [:span {:class (str "origin " (name o))} (origin-label o)])

(defn- table [caption headers rows]
  [:table
   [:caption.sr caption]
   [:thead [:tr (for [h headers] [:th {:scope "col"} h])]]
   [:tbody rows]])

(defn- links-table [links]
  (table "cabling" ["switch port" "iface" "native" "speed"]
         (for [p links]
           [:tr [:th {:scope "row"} (port-go p)]
            [:td (or (:interface p) "")]
            [:td (net-go (:native p)) (when (:tagged p) [:span.muted " +tagged"])]
            [:td (speed (:speed p))]])))

(defn- machine-panel [docs-root m]
  (let [parent (:parent m)]
    (panel (:sel m) (:id m) (name (:kind m))
           (list
            [:p (:purpose m)]
            (facts (cond-> [["parent" (if parent (machine-go parent) "none, bare metal")]
                            ["type" (:type m)]
                            ["role" (:role m)]
                            ["os" (if (str/blank? (:os m)) "unknown" (:os m))]
                            ["hardware" (if (str/blank? (:hardware m)) "unknown" (:hardware m))]]
                     (:ram-mib m) (conj ["ram" (ram (:ram-mib m))])
                     true         (conj ["address" (address m)]
                                        ["interface" (or (get-in m [:address :interface]) "unknown")]
                                        ["managed" (if (:managed m) "by Nix" "no")]
                                        ["docs" (doc-link docs-root (:doc m))])))
            [:h3 (str "networks (" (count (:nets m)) ")")]
            (if (seq (:nets m))
              (table "networks" ["network" "addresses"]
                     (for [n (:nets m)]
                       [:tr [:th {:scope "row"} (net-go (:net n) (list [:span.dot] (:net n)))]
                        [:td (str/join ", " (:ipv4s n))]]))
              [:p.muted "no site address"])
            (when (seq (:links m))
              (list [:h3 (str "cabling (" (count (:links m)) ")")] (links-table (:links m))))
            (when (seq (:guests m))
              (list [:h3 (str "guests (" (count (:guests m)) ")")]
                    [:ul.plain (for [g (:guests m)]
                                 [:li (machine-go g) " " [:span.muted (:type (machine g))]])]))
            [:h3 (str "services (" (count (:services m)) ")")]
            (if (seq (:services m))
              [:ul.plain.svcs (for [s (:services m)]
                                [:li (service-go (:name s)) " " (origin-tag (:origin s))])]
              [:p.muted "none"])))))

(defn- kind-on [id]
  (let [m (machine id)]
    (list (name (:kind m)) (when (:parent m) (list " on " (machine-go (:parent m)))))))

(defn- service-panel [docs-root s]
  (panel (:sel s) (:name s) "service"
         (list
          (facts [["origin" (if (= 1 (count (:origins s)))
                              (origin-tag (first (:origins s)))
                              (list (interpose " " (map origin-tag (:origins s)))
                                    [:span.muted " (differs per machine)"]))]
                  ["docs" (doc-link docs-root (:doc s))]])
          [:h3 (str "runs on (" (count (:on s)) ")")]
          (table "machines" ["machine" "kind" "origin"]
                 (for [{id :machine o :origin} (:on s)]
                   [:tr [:th {:scope "row"} (machine-go id)] [:td (kind-on id)] [:td (origin-tag o)]])))))

(defn- net-panel [n]
  (let [ports  (for [sw (vals (:switches *model*)) p (:ports sw)] p)
        native (sort-by (juxt :switch #(parse-long (:port %))) (filter #(= (:id n) (:native %)) ports))
        trunks (count (filter #(and (:tagged %) (not= (:id n) (:native %))) ports))]
    (panel (:sel n) (:id n) "network"
           (list
            (facts [["vlan" (vlan n)]
                    ["cidr" (:cidr n)]
                    ["domain" (:domain n)]
                    ["color" (list [:span.dot {:style (str "--net:" (:color n))}] [:code (:color n)])]
                    ["trunks" (str "tagged on " trunks " trunk ports")]])
            [:p
             [:button.link {:type "button" :data-on:click "$tab = 'hosts'" :data-show "$tab !== 'hosts'"}
              "light it up on the hosts tab"]
             [:span.muted {:data-show "$tab === 'hosts'"} "lit on every host card"]]
            [:h3 (str "machines (" (count (:members n)) ")")]
            (if (seq (:members n))
              (table "machines" ["machine" "kind" "addresses"]
                     (for [{id :machine ipv4s :ipv4s} (:members n)]
                       [:tr [:th {:scope "row"} (machine-go id)] [:td (kind-on id)]
                        [:td (str/join ", " ipv4s)]]))
              [:p.muted "none"])
            (when (seq native)
              (list [:h3 (str "native on switch ports (" (count native) ")")]
                    (table "switch ports" ["switch port" "device" "speed"]
                           (for [p native]
                             [:tr [:th {:scope "row"} (port-go p)] [:td (device-go (:machine p))]
                              [:td (speed (:speed p))]]))))
            (when (seq (:devices n))
              (list [:h3 (str "other devices (" (count (:devices n)) ")")]
                    (table "other devices" ["name" "addresses"]
                           (for [d (:devices n)]
                             [:tr [:th {:scope "row"} (device-go (:name d))] [:td (str/join ", " (:ipv4s d))]]))))))))

(defn- switch-panel [sw]
  (panel (:sel sw) (:id sw) "switch"
         (list
          (facts [["model" (:model sw)]
                  ["ports" (str (count (:ports sw)) " cabled")]
                  ["plugged into" (if (seq (:uplinks sw))
                              (interpose ", " (map port-go (:uplinks sw)))
                              [:span.muted "none known"])]])
          [:h3 "ports"]
          (table "ports" ["port" "device" "iface" "native" "speed"]
                 (for [p (:ports sw)]
                   [:tr {:data-class:on (get (port-light p) :data-class:on)}
                    [:th {:scope "row"} (:port p)]
                    [:td (device-go (:machine p))]
                    [:td (or (:interface p) "")]
                    [:td (net-go (:native p)) (when (:tagged p) [:span.muted " +tagged"])]
                    [:td (speed (:speed p))]])))))

(def ^:private keys-expr
  (str "evt.key === 'Escape' ? ($sel = '', document.activeElement.blur())"
       " : evt.target.matches('input') || evt.ctrlKey || evt.metaKey || evt.altKey ? null"
       " : evt.key === '/' ? (evt.preventDefault(), $search.focus())"
       " : evt.key === 'h' ? ($tab = 'hosts')"
       " : evt.key === 'n' ? ($tab = 'networks')"
       " : evt.key === 'c' ? ($tab = 'cabling')"
       " : null"))

(def ^:private panel-effect
  "Moves focus to the open panel heading when the selection changes."
  (str "$sel && requestAnimationFrame(() => { el.scrollTop = 0;"
       " [...el.querySelectorAll('.detail')].find(d => d.checkVisibility())?.querySelector('h2').focus({preventScroll: true}) })"))

(def ^:private tabs
  [["hosts" "h"] ["networks" "n"] ["cabling" "c"]])

(defn- signals []
  {:q    ""
   :tab  "hosts"
   :sel  ""
   :open (into {} (for [m (vals (:machines *model*)) :when (= :host (:kind m))] [(ident (:id m)) false]))
   :more (into {}
               (concat (for [m (vals (:machines *model*)) :when (< fold-over (count (:services m)))]
                         [(ident (:id m)) false])
                       (for [n (vals (:networks *model*)) :when (< fold-over (count (:devices n)))]
                         [(str "net_" (ident (:id n))) false])))})

(defn- tab-panel [id body]
  [:div (cond-> {:role "tabpanel" :aria-labelledby (str "tab-" id) :class id
                 :data-show (str "$tab === " (js id))}
          (not= id "hosts") (assoc :style "display:none"))
   body])

(defn render
  "Returns the explorer page of `model` as an HTML string. `assets` holds the
  `:css`, `:datastar` source and base64 `:font`; `docs-root` is the directory
  that docs links point into."
  [model {:keys [css datastar font]} docs-root]
  (binding [*model* model]
    (let [machines (vals (:machines model))
          hosts    (count (filter #(= :host (:kind %)) machines))]
      (str
       "<!doctype html>\n"
       (h/html
        [:html {:lang "en"}
         [:head
          [:meta {:charset "utf-8"}]
          [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
          [:meta {:name "color-scheme" :content "dark"}]
          [:title "fleet explorer"]
          [:style (h/raw (str "@font-face { font-family: \"JetBrains Mono\"; font-weight: 100 800;"
                              " src: url(data:font/woff2;base64," font ") format(\"woff2\"); }\n" css))]
          [:script {:type "module"} (h/raw datastar)]]
         [:body
          [:div#app {:data-signals          (js (signals))
                     :data-computed:ql      "$q.trim().toLowerCase()"
                     :data-class:has-detail "$sel !== ''"
                     :data-class:netfocus   "$sel.startsWith('net:')"
                     :data-on:keydown__window keys-expr}
           [:header.top
            [:h1 [:span.prompt "fleet"] " "
             [:span.muted (str hosts " hosts, " (- (count machines) hosts) " guests, "
                               (count (:services model)) " services, " (count (:networks model)) " networks, "
                               (count (:switches model)) " switches")]]
            [:div.tabs {:role "tablist" :aria-label "View"}
             (for [[id k] tabs]
               [:button {:type "button" :role "tab" :id (str "tab-" id)
                         :aria-selected (str (= id "hosts"))
                         :data-attr:aria-selected (str "$tab === " (js id) " ? 'true' : 'false'")
                         :data-on:click (str "$tab = " (js id))}
                [:kbd k] " " id])]
            [:label.search [:kbd "/"]
             [:input {:type "search" :placeholder "filter: name, ip, service, network, switch"
                      :aria-label "Filter the fleet" :data-bind:q "" :data-ref:search ""
                      :autocomplete "off" :spellcheck "false"}]]]
           [:main
            (tab-panel "hosts" (hosts-tab))
            (tab-panel "networks" (networks-tab))
            (tab-panel "cabling" (cabling-tab))]
           [:aside.panel {:style "display:none" :data-show "$sel !== ''" :aria-label "Details"
                          :data-effect panel-effect}
            [:button.close {:type "button" :data-on:click "$sel = ''" :aria-label "Close details"}
             [:kbd "esc"] " close"]
            (for [m (sort-by :id machines)] (machine-panel docs-root m))
            (for [s (sort-by (comp str/lower-case :name) (vals (:services model)))] (service-panel docs-root s))
            (for [id (:net-order model)] (net-panel (net id)))
            (for [sw (sort-by :id (vals (:switches model)))] (switch-panel sw))]
           [:footer.keys.muted [:kbd "/"] " search " [:kbd "esc"] " close " [:kbd "h"] [:kbd "n"] [:kbd "c"]
            " view · click any name to open it"]]]])
       "\n"))))

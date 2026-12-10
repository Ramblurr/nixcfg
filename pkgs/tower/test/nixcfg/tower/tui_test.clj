(ns nixcfg.tower.tui-test
  (:require
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.service :as service]
   [nixcfg.tower.tui :as tui]
   [nixcfg.tower.view :as view]
   [ol.briar.data :as briar-data]
   [ol.briar.test :as kit])
  (:import
   [java.time Instant]))

(def ^:private now (Instant/parse "2026-12-03T17:00:00Z"))

(def ^:private world
  (let [raw (fixtures/snapshot "calm")]
    (:world (service/step {:rev 0 :events []} raw (Instant/parse (:at raw)) 30 {} #{}))))

(defn- unwrap [res]
  (if (briar-data/with-fx? res) (:db res) res))

(defn- fx-of [res]
  (if (briar-data/with-fx? res) (:fx res) []))

(defn- db [& {:as opts}]
  (tui/initial-db (merge {:url "http://127.0.0.1:1" :now now} opts)))

(defn- step
  ([d action] (unwrap (tui/handle d action)))
  ([d event data] (unwrap (tui/handle d [:tower/sse {:event event :data data} now]))))

(defn- with-state [d state events]
  (step d "snapshot" {:rev 1 :state state :events events :looked {}}))

(defn- parse-stream [lines]
  (second (reduce (fn [[acc out] line]
                    (let [[acc message] (tui/sse-step acc line)]
                      [acc (cond-> out message (conj message))]))
                  [{} []] lines)))

(deftest a-stream-block-parses-at-its-blank-line
  (is (= [{:event "ping" :data {:at "t" :source-age-s {:serve 3}}}
          {:event "state" :data {:rev 2}}]
         (parse-stream ["event: ping" "data: {\"at\": \"t\", \"source-age-s\": {\"serve\": 3}}" ""
                        ": a comment" "" "event: state" "data: {\"rev\": 2}" ""]))))

(deftest the-first-snapshot-rings-nothing-and-later-items-ring-once
  (let [state (:state world)
        m1    (with-state (db) state (:events world))
        item  {:id "held/x/r" :rule "held" :subject "x" :why "held" :dismissable? false}
        m2    (step m1 "state" {:rev 2 :state (update state :needs-you conj item)})
        m3    (step m2 "state" {:rev 3 :state (update state :needs-you conj item)})]
    (is (= [[0 (mapv :id (:needs-you state))] [1 ["x — held"]] [0 []]]
           [[(get-in m1 [:last-fx :bells]) (vec (get-in m1 [:ui :alerted]))]
            [(get-in m2 [:last-fx :bells]) (get-in m2 [:last-fx :notify])]
            [(get-in m3 [:last-fx :bells]) (get-in m3 [:last-fx :notify])]]))))

(deftest two-new-items-in-one-push-ring-twice
  (let [state (:state world)
        m1    (with-state (db) state (:events world))
        items [{:id "held/a/r" :subject "a" :why "held"} {:id "held/b/r" :subject "b" :why "held"}]
        m2    (step m1 "state" {:rev 2 :state (update state :needs-you into items)})]
    (is (= 2 (get-in m2 [:last-fx :bells])))))

(deftest the-toggles-silence-the-bell-and-the-desktop
  (let [state (:state world)
        m1    (with-state (db :notify {:bell false :desktop false}) state (:events world))
        m2    (step m1 "state" {:rev 2 :state (assoc state :needs-you [{:id "new/1" :subject "x" :why "y"}])})]
    (is (= [0 []] [(get-in m2 [:last-fx :bells]) (get-in m2 [:last-fx :notify])]))))

(deftest j-and-k-move-the-fleet-selection-and-clamp
  (let [m (assoc-in (with-state (db) (:state world) (:events world)) [:ui :section] :fleet)]
    (is (= [nil "debord" "addams"]
           [(get-in m [:ui :sel :fleet])
            (get-in (step m [:tower/move 1]) [:ui :sel :fleet])
            (get-in (-> m (step [:tower/move -1]) (step [:tower/move -1])) [:ui :sel :fleet])]))))

(deftest enter-opens-the-detail-moving-keeps-it-and-esc-closes-it
  (let [m (assoc-in (with-state (db) (:state world) (:events world)) [:ui :section] :fleet)]
    (is (= [false true ["debord" true] false]
           [(get-in m [:ui :detail?])
            (get-in (step m [:tower/open-detail]) [:ui :detail?])
            (let [m2 (-> m (step [:tower/open-detail]) (step [:tower/move 1]))]
              [(get-in m2 [:ui :sel :fleet]) (get-in m2 [:ui :detail?])])
            (get-in (-> m (step [:tower/open-detail]) (step [:tower/close-detail])) [:ui :detail?])]))))

(deftest tab-skips-sections-without-items
  (let [m (-> (with-state (db) (assoc (:state world) :needs-you []) (:events world))
              (assoc-in [:ui :section] :fleet))]
    (is (= [:events :fleet]
           [(get-in (step m [:tower/cycle-section 1]) [:ui :section])
            (get-in (-> m (step [:tower/cycle-section 1]) (step [:tower/cycle-section 1])) [:ui :section])]))))

(deftest scrolling-back-pauses-the-tail-and-g-resumes-it
  (let [m  (assoc-in (with-state (db) (:state world) (:events world)) [:ui :section] :events)
        up (step m [:tower/move -1])]
    (is (= [[false false] [true true] [false nil]]
           [[(boolean (get-in m [:ui :paused?])) (boolean (get-in m [:ui :sel :events]))]
            [(get-in up [:ui :paused?]) (some? (get-in up [:ui :sel :events]))]
            (let [m2 (step up [:tower/resume-tail])]
              [(get-in m2 [:ui :paused?]) (get-in m2 [:ui :sel :events])])]))))

(deftest f-cycles-the-filter-only-in-the-log
  (let [m (with-state (db) (:state world) (:events world))]
    (is (= [:problems :all]
           [(get-in (step (assoc-in m [:ui :section] :events) [:tower/cycle-filter]) [:ui :filter])
            (get-in (step (assoc-in m [:ui :section] :fleet) [:tower/cycle-filter]) [:ui :filter])]))))

(deftest the-divider-moves-on-focus-to-where-casey-left
  (let [looked  "2026-12-03T16:00:00Z"
        left    (.plusSeconds now 60)
        start   (fn [opts]
                  (-> (tui/initial-db (merge {:url "http://127.0.0.1:1" :now now} opts))
                      (step "snapshot" {:rev 1 :state (:state world) :events (:events world) :looked {:tui looked}})))
        m       (start {})
        keyed   (step m [:tower/move 1])
        blurred (step keyed [:tower/blur left])
        focused (step blurred [:tower/focus])
        off     (-> (start {:notify {:focus-marks-looked false}})
                    (step [:tower/blur left])
                    (step [:tower/focus]))]
    (is (= [looked looked looked (str left) looked]
           (mapv #(get-in % [:ui :looked-at]) [m keyed blurred focused off])))))

(def ^:private dismissable-state
  (assoc (:state world) :needs-you [{:id "rejected/r1" :rule "rejected-mine" :subject "r1"
                                     :why "rejected" :dismissable? true}]))

(deftest d-dismisses-only-a-dismissable-needs-item
  (let [m    (assoc-in (with-state (db) dismissable-state (:events world)) [:ui :section] :needs)
        kept (update dismissable-state :needs-you (fn [items] [(assoc (first items) :dismissable? false)]))
        m2   (assoc-in (with-state (db) kept (:events world)) [:ui :section] :needs)]
    (is (= [["rejected/r1"] []]
           [(vec (get-in (step m [:tower/dismiss]) [:ui :pending-dismiss]))
            (vec (get-in (step m2 [:tower/dismiss]) [:ui :pending-dismiss]))]))))

(deftest a-failed-dismissal-comes-back
  (let [m  (assoc-in (with-state (db) dismissable-state (:events world)) [:ui :section] :needs)
        m  (step m [:tower/dismiss])
        id (first (get-in m [:ui :pending-dismiss]))]
    (is (= [[] [id]]
           [(vec (get-in (step m [:tower/dismiss-result {:ok? false :id id}]) [:ui :pending-dismiss]))
            (vec (get-in (step m [:tower/dismiss-result {:ok? true :id id}]) [:ui :pending-dismiss]))]))))

(deftest q-emits-briar-quit-clears-title-and-sync-posts-looked
  (let [m   (with-state (db) (:state world) (:events world))
        res (tui/handle m [:tower/quit now])
        fx  (fx-of res)]
    (is (= [true true true]
           [(boolean (some #{[:briar/quit]} fx))
            (boolean (some #{[:briar/window-title ""]} fx))
            (boolean (some #(and (= :tower/post (first %))
                                 (= "/looked" (second %))
                                 (:sync? (nth % 4)))
                           fx))]))))

(deftest app-theme-is-a-function-and-survives-terminal-colors
  (let [a (tui/app {:url "http://127.0.0.1:1"})]
    (is (fn? (:theme a)))
    (kit/with-driver [d a {:cols 80 :rows 24 :caps {:caps {:no-color {:value true :source :env}}}}]
      (is (some? (kit/screen d))))))

(deftest a-ping-moves-the-read-times-so-ages-keep-time
  (let [m  (with-state (db) (:state world) (:events world))
        m2 (step m "ping" {:at "2026-12-03T17:00:20Z" :as-of "2026-12-03T17:00:19Z"
                           :source-age-s {:serve 3}})]
    (is (= ["2026-12-03T17:00:19Z" "2026-12-03T17:00:17Z"]
           [(get-in m2 [:state :as-of]) (get-in m2 [:state :sources :serve :read-at])]))))

(deftest silence-past-two-pings-says-tower-is-gone
  (let [m  (with-state (db) (:state world) (:events world))
        m2 (step m [:tower/tick (.plusSeconds now 40) false])]
    (is (= [false (str now)]
           [(get-in m2 [:ui :link :connected?]) (get-in m2 [:ui :link :since])]))))

(deftest a-lost-stream-marks-the-link-and-keeps-the-first-loss
  (let [m  (with-state (db) (:state world) (:events world))
        at (Instant/parse "2026-12-03T17:01:00Z")
        m2 (step m [:tower/link {:connected? false :at at} now])
        m3 (step m2 [:tower/link {:connected? false :at now} now])]
    (is (= [[false (str at)] (str at)]
           [[(get-in m2 [:ui :link :connected?]) (get-in m2 [:ui :link :since])]
            (get-in m3 [:ui :link :since])]))))

(deftest the-first-state-sets-the-baseline-even-after-an-empty-snapshot
  (let [state (update (:state world) :needs-you conj {:id "held/x/r" :subject "x" :why "held"})
        cold  (-> (db)
                  (step "snapshot" {:rev 0 :state nil :events [] :looked {}})
                  (step "state" {:rev 1 :state state}))
        again (-> (with-state (db) state (:events world))
                  (step "snapshot" {:rev 0 :state nil :events [] :looked {}})
                  (step "state" {:rev 1 :state state}))]
    (is (= [[0 []] [0 []]]
           [[(get-in cold [:last-fx :bells]) (get-in cold [:last-fx :notify])]
            [(get-in again [:last-fx :bells]) (get-in again [:last-fx :notify])]]))))

(deftest j-at-the-tail-keeps-following-the-newest-event
  (let [m     (assoc-in (with-state (db) (:state world) (:events world)) [:ui :section] :events)
        newer (assoc (last (:events world)) :id "sweep/newer" :at "2026-12-03T17:00:00Z" :text "sweep failed")
        pick  (fn [m]
                (let [m    (step m "events" {:events [newer]})
                      coll (:events (view/items (:state m) (:events m) (:ui m)))]
                  (:id (first (view/selected :events coll (:ui m))))))
        back  (-> m (step [:tower/move -1]) (step [:tower/move 1]))]
    (is (= ["sweep/newer" "sweep/newer" false]
           [(pick (step m [:tower/move 1])) (pick back) (get-in back [:ui :paused?])]))))

(deftest driver-handles-keys-clicks-and-quit-end-to-end
  (let [init (assoc (with-state (db) (:state world) (:events world))
                    :ui (assoc (view/default-ui) :section :fleet :zone "UTC" :link {:connected? true}))
        a    (assoc (tui/app {:url "http://127.0.0.1:1"
                              :fx  {:tower/post (fn [_ _ _ _ & _] nil)}})
                    :init init)]
    (kit/with-driver [d a {:cols 120 :rows 40}]
      (kit/press d \j)
      (is (= "debord" (get-in (kit/db d) [:ui :sel :fleet])))
      (kit/press-keys d "RET")
      (is (true? (get-in (kit/db d) [:ui :detail?])))
      (kit/press-keys d "ESC")
      (is (false? (get-in (kit/db d) [:ui :detail?])))
      (kit/click d [:fleet "dewey"])
      (is (= "dewey" (get-in (kit/db d) [:ui :sel :fleet])))
      (kit/click d :events-filter)
      (is (= :problems (get-in (kit/db d) [:ui :filter])))
      (kit/press d \q)
      (is (kit/halted? d)))))

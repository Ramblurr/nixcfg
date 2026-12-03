(ns nixcfg.tower.tui-test
  (:require
   [charm.message :as msg]
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.service :as service]
   [nixcfg.tower.tui :as tui]
   [nixcfg.tower.view :as view])
  (:import
   [java.time Instant]
   [java.util.concurrent LinkedBlockingQueue]))

(def ^:private now (Instant/parse "2026-12-03T17:00:00Z"))

(def ^:private world
  (let [raw (fixtures/snapshot "calm")]
    (:world (service/step {:rev 0 :events []} raw (Instant/parse (:at raw)) 30 {} #{}))))

(defn- model [& {:as opts}]
  (tui/initial-model (merge {:url "http://127.0.0.1:1" :inbox (LinkedBlockingQueue.)} opts)))

(defn- with-state [model state events]
  (first (tui/update-model model {:type :inbox
                                  :msgs [{:type :sse :event "snapshot"
                                          :data {:rev 1 :state state :events events :looked {}}}]}
                           now)))

(defn- key [model k & opts] (first (tui/update-model model (apply msg/key-press k opts) now)))

(defn- parse-stream [lines]
  (second (reduce (fn [[acc out] line]
                    (let [[acc message] (tui/sse-step acc line)] [acc (cond-> out message (conj message))]))
                  [{} []] lines)))

(deftest a-stream-block-parses-at-its-blank-line
  (is (= [{:event "ping" :data {:at "t" :source-age-s {:serve 3}}} {:event "state" :data {:rev 2}}]
         (parse-stream ["event: ping" "data: {\"at\": \"t\", \"source-age-s\": {\"serve\": 3}}" ""
                        ": a comment" "" "event: state" "data: {\"rev\": 2}" ""]))))

(deftest the-first-snapshot-rings-nothing-and-later-items-ring-once
  (let [state (:state world)
        m1    (with-state (model) state (:events world))
        item  {:id "held/x/r" :rule "held" :subject "x" :why "held" :dismissable? false}
        m2    (first (tui/update-model m1 {:type :inbox
                                           :msgs [{:type :sse :event "state"
                                                   :data {:rev 2 :state (update state :needs-you conj item)}}]}
                                       now))
        m3    (first (tui/update-model m2 {:type :inbox
                                           :msgs [{:type :sse :event "state"
                                                   :data {:rev 3 :state (update state :needs-you conj item)}}]}
                                       now))]
    (is (= [[0 (mapv :id (:needs-you state))] [1 ["x — held"]] [0 []]]
           [[(get-in m1 [:fx :bells]) (vec (get-in m1 [:ui :alerted]))]
            [(:bells (:fx m2)) (:notify (:fx m2))]
            [(:bells (:fx m3)) (:notify (:fx m3))]]))))

(deftest two-new-items-in-one-push-ring-twice
  (let [state (:state world)
        m1    (with-state (model) state (:events world))
        items [{:id "held/a/r" :subject "a" :why "held"} {:id "held/b/r" :subject "b" :why "held"}]
        m2    (first (tui/update-model m1 {:type :inbox
                                           :msgs [{:type :sse :event "state"
                                                   :data {:rev 2 :state (update state :needs-you into items)}}]}
                                       now))]
    (is (= 2 (:bells (:fx m2))))))

(deftest the-toggles-silence-the-bell-and-the-desktop
  (let [state (:state world)
        m1    (with-state (model :notify {:bell false :desktop false}) state (:events world))
        m2    (first (tui/update-model m1 {:type :inbox
                                           :msgs [{:type :sse :event "state"
                                                   :data {:rev 2 :state (assoc state :needs-you
                                                                               [{:id "new/1" :subject "x" :why "y"}])}}]}
                                       now))]
    (is (= [0 []] [(:bells (:fx m2)) (:notify (:fx m2))]))))

(deftest j-and-k-move-the-fleet-selection-and-clamp
  (let [m (with-state (model) (:state world) (:events world))
        m (assoc-in m [:ui :section] :fleet)]
    (is (= [nil "debord" "addams"]
           [(get-in m [:ui :sel :fleet])
            (get-in (key m "j") [:ui :sel :fleet])
            (get-in (key (key m "k") "k") [:ui :sel :fleet])]))))

(deftest enter-opens-the-detail-moving-keeps-it-and-esc-closes-it
  (let [m (assoc-in (with-state (model) (:state world) (:events world)) [:ui :section] :fleet)]
    (is (= [false true ["debord" true] false]
           [(get-in m [:ui :detail?])
            (get-in (key m :enter) [:ui :detail?])
            (let [m2 (key (key m :enter) "j")] [(get-in m2 [:ui :sel :fleet]) (get-in m2 [:ui :detail?])])
            (get-in (key (key m :enter) :escape) [:ui :detail?])]))))

(deftest tab-skips-sections-without-items
  (let [m (with-state (model) (assoc (:state world) :needs-you []) (:events world))
        m (assoc-in m [:ui :section] :fleet)]
    (is (= [:events :fleet]
           [(get-in (key m :tab) [:ui :section]) (get-in (key (key m :tab) :tab) [:ui :section])]))))

(deftest scrolling-back-pauses-the-tail-and-g-resumes-it
  (let [m (assoc-in (with-state (model) (:state world) (:events world)) [:ui :section] :events)
        up (key m "k")]
    (is (= [[false false] [true true] [false nil]]
           [[(boolean (get-in m [:ui :paused?])) (boolean (get-in m [:ui :sel :events]))]
            [(get-in up [:ui :paused?]) (some? (get-in up [:ui :sel :events]))]
            (let [m2 (key up "g")] [(get-in m2 [:ui :paused?]) (get-in m2 [:ui :sel :events])])]))))

(deftest f-cycles-the-filter-only-in-the-log
  (let [m (with-state (model) (:state world) (:events world))]
    (is (= [:problems :all]
           [(get-in (key (assoc-in m [:ui :section] :events) "f") [:ui :filter])
            (get-in (key (assoc-in m [:ui :section] :fleet) "f") [:ui :filter])]))))

(deftest the-divider-moves-on-focus-to-where-casey-left
  (let [looked  "2026-12-03T16:00:00Z"
        left    (.plusSeconds now 60)
        back    (.plusSeconds now 600)
        start   (fn [opts] (-> (tui/initial-model (merge {:url "http://127.0.0.1:1" :inbox (LinkedBlockingQueue.)} opts))
                               (tui/update-model {:type :inbox
                                                  :msgs [{:type :sse :event "snapshot"
                                                          :data {:rev 1 :state (:state world) :events (:events world)
                                                                 :looked {:tui looked}}}]}
                                                 now)
                               first))
        step    (fn [m message at] (first (tui/update-model m message at)))
        m       (start {})
        keyed   (key m "j")
        blurred (step keyed (msg/blur) left)
        focused (step blurred (msg/focus) back)
        off     (-> (start {:notify {:focus-marks-looked false}}) (step (msg/blur) left) (step (msg/focus) back))]
    (is (= [looked looked looked (str left) looked]
           (mapv #(get-in % [:ui :looked-at]) [m keyed blurred focused off])))))

(def ^:private dismissable-state
  (assoc (:state world) :needs-you [{:id "rejected/r1" :rule "rejected-mine" :subject "r1"
                                     :why "rejected" :dismissable? true}]))

(deftest d-dismisses-only-a-dismissable-needs-item
  (let [m     (assoc-in (with-state (model) dismissable-state (:events world)) [:ui :section] :needs)
        kept  (update dismissable-state :needs-you (fn [items] [(assoc (first items) :dismissable? false)]))
        m2    (assoc-in (with-state (model) kept (:events world)) [:ui :section] :needs)]
    (is (= [["rejected/r1"] []]
           [(vec (get-in (key m "d") [:ui :pending-dismiss]))
            (vec (get-in (key m2 "d") [:ui :pending-dismiss]))]))))

(deftest a-failed-dismissal-comes-back
  (let [m (assoc-in (with-state (model) dismissable-state (:events world)) [:ui :section] :needs)
        m (key m "d")
        id (first (get-in m [:ui :pending-dismiss]))]
    (is (= [[] [id]]
           [(vec (get-in (first (tui/update-model m {:type :dismiss-result :ok? false :id id} now))
                         [:ui :pending-dismiss]))
            (vec (get-in (first (tui/update-model m {:type :dismiss-result :ok? true :id id} now))
                         [:ui :pending-dismiss]))]))))

(deftest resize-sets-the-size-and-q-returns-a-command
  (let [m  (model)
        m2 (first (tui/update-model m (msg/window-size 120 40) now))
        [_ cmd] (tui/update-model m (msg/key-press "q") now)]
    (is (= [[120 40] true] [(get-in m2 [:ui :size]) (some? cmd)]))))

(deftest a-ping-moves-the-read-times-so-ages-keep-time
  (let [m  (with-state (model) (:state world) (:events world))
        m2 (first (tui/update-model m {:type :inbox
                                       :msgs [{:type :sse :event "ping"
                                               :data {:at "2026-12-03T17:00:20Z" :as-of "2026-12-03T17:00:19Z"
                                                      :source-age-s {:serve 3}}}]}
                                    now))]
    (is (= ["2026-12-03T17:00:19Z" "2026-12-03T17:00:17Z"]
           [(get-in m2 [:state :as-of]) (get-in m2 [:state :sources :serve :read-at])]))))

(deftest silence-past-two-pings-says-tower-is-gone
  (let [m  (with-state (model) (:state world) (:events world))
        m2 (first (tui/update-model m {:type :inbox :msgs []} (.plusSeconds now 40)))]
    (is (= [false (str now)]
           [(get-in m2 [:ui :link :connected?]) (get-in m2 [:ui :link :since])]))))

(deftest a-lost-stream-marks-the-link-and-keeps-the-first-loss
  (let [m  (with-state (model) (:state world) (:events world))
        at (Instant/parse "2026-12-03T17:01:00Z")
        m2 (first (tui/update-model m {:type :inbox :msgs [{:type :link :connected? false :at at}]} now))
        m3 (first (tui/update-model m2 {:type :inbox :msgs [{:type :link :connected? false :at now}]} now))]
    (is (= [[false (str at)] (str at)]
           [[(get-in m2 [:ui :link :connected?]) (get-in m2 [:ui :link :since])]
            (get-in m3 [:ui :link :since])]))))

(defn- push [model event data]
  (first (tui/update-model model {:type :inbox :msgs [{:type :sse :event event :data data}]} now)))

(deftest the-first-state-sets-the-baseline-even-after-an-empty-snapshot
  (let [state (update (:state world) :needs-you conj {:id "held/x/r" :subject "x" :why "held"})
        cold  (-> (model)
                  (push "snapshot" {:rev 0 :state nil :events [] :looked {}})
                  (push "state" {:rev 1 :state state}))
        again (-> (with-state (model) state (:events world))
                  (push "snapshot" {:rev 0 :state nil :events [] :looked {}})
                  (push "state" {:rev 1 :state state}))]
    (is (= [[0 []] [0 []]]
           [[(:bells (:fx cold)) (:notify (:fx cold))] [(:bells (:fx again)) (:notify (:fx again))]]))))

(deftest j-at-the-tail-keeps-following-the-newest-event
  (let [m     (assoc-in (with-state (model) (:state world) (:events world)) [:ui :section] :events)
        newer (assoc (last (:events world)) :id "sweep/newer" :at "2026-12-03T17:00:00Z" :text "sweep failed")
        pick  (fn [m] (let [m (push m "events" {:events [newer]})
                            coll (:events (view/items (:state m) (:events m) (:ui m)))]
                        (:id (first (view/selected :events coll (:ui m))))))
        back  (key (key m "k") "j")]
    (is (= ["sweep/newer" "sweep/newer" false]
           [(pick (key m "j")) (pick back) (get-in back [:ui :paused?])]))))

(ns nixcfg.tower.view-test
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.service :as service]
   [nixcfg.tower.tui :as tui]
   [nixcfg.tower.view :as view]
   [ol.briar.test :as kit]
   [ol.briar.theme :as theme])
  (:import
   [java.time Instant]))

(defn- world [raw]
  (:world (service/step {:rev 0 :events []} raw (Instant/parse (:at raw)) 30 {} #{})))

(defn- scenario [name ticks]
  (let [file   (str (io/file (io/resource (str "scenarios/" name ".edn"))))
        reader (service/fake-reader file)
        t0     (Instant/parse (:at (fixtures/snapshot "calm")))]
    (reduce (fn [w _] (:world (service/step w (reader (:raw w) t0) t0 0 {} #{})))
            {:rev 0 :raw {} :events []} (range ticks))))

(def ^:private calm (world (fixtures/snapshot "calm")))

(def ^:private landing (world (fixtures/snapshot "landing")))

(def ^:private needs (scenario "needs-you" 3))

(def ^:private down (scenario "fake-down-serve" 5))

(def ^:private nixbot-old (scenario "nixbot-old" 1))

(def ^:private base-ui
  (assoc (view/default-ui) :zone "UTC" :link {:connected? true}
         :looked-at "2026-12-03T16:20:00Z"))

(defn- now-of [w seconds]
  (.plusSeconds (Instant/parse (get-in w [:state :sources :serve :read-at])) seconds))

(defn- render-screen
  ([w ui now [cols rows]]
   (render-screen (:state w) (:events w) ui now [cols rows]))
  ([state events ui now [cols rows]]
   (let [a (assoc (tui/app {:url "http://127.0.0.1:1" :now now :ui ui})
                  :init (assoc (tui/initial-db {:url "http://127.0.0.1:1" :now now :ui ui})
                               :state state :events events))]
     (kit/with-driver [d a {:cols cols :rows rows}]
       (str/join "\n" (kit/screen d))))))

(defn- links-in
  "Returns all `:link` URLs anywhere in hiccup `node`."
  [node]
  (cond
    (vector? node)
    (let [[_ maybe-attrs & more] node
          attrs (when (map? maybe-attrs) maybe-attrs)
          kids  (if attrs more (cons maybe-attrs more))]
      (concat (when-let [u (or (:link attrs) (:url attrs))] [u])
              (mapcat links-in kids)))

    (sequential? node)
    (mapcat links-in node)

    :else nil))

(def ^:private scenario-worlds
  [["calm" calm 4] ["landing" landing 4] ["needs-you" needs 4] ["stale" down 42] ["nixbot-old" nixbot-old 4]])

(deftest every-scenario-renders-within-the-pane-at-both-sizes
  (doseq [[name w seconds] scenario-worlds
          [cols rows :as size] [[120 40] [80 24]]
          :let [text  (render-screen w base-ui (now-of w seconds) size)
                lines (str/split-lines text)]]
    (is (= [rows true] [(count lines) (every? #(<= (count %) cols) lines)])
        (str name " at " size))))

(deftest all-clear-is-one-dim-line
  (let [state (assoc (:state calm) :needs-you [])
        text  (render-screen state (:events calm) base-ui (now-of calm 4) [120 40])]
    (is (= [true false]
           [(str/includes? text "ALL CLEAR · nothing needs you")
            (str/includes? text "NEEDS YOU (")]))))

(deftest a-command-shows-only-in-its-items-detail
  (let [now    (now-of needs 4)
        closed (render-screen needs (assoc base-ui :section :needs) now [120 40])
        open   (render-screen needs (assoc base-ui :section :needs :detail? true) now [120 40])]
    (is (= [false true]
           [(str/includes? closed "land-queue freeze")
            (str/includes? open "land-queue freeze")]))))

(deftest an-open-detail-follows-the-selection
  (let [now  (now-of needs 4)
        held (some #(when (= "held" (:rule %)) %) (get-in needs [:state :needs-you]))
        ui   (assoc base-ui :section :needs :detail? true :sel {:needs (:id held)})
        text (render-screen needs ui now [120 40])]
    (is (= [true false]
           [(str/includes? text "deploy release quine")
            (str/includes? text "land-queue freeze")]))))

(deftest the-fleet-is-alphabetical-with-guests-under-their-host
  (let [names (mapv :name (view/fleet-items (:state calm)))]
    (is (= [["addams" "debord" "ward" "dewey" "immich-home" "opencloud-home"] true]
           [(subvec names 0 6)
            (= (sort (map :name (:fleet (:state calm)))) (map :name (:fleet (:state calm))))]))))

(deftest reboot-pending-has-its-own-icon-and-accent-colour
  (let [state (update-in (:state calm) [:fleet 0 :reboot]
                         merge {:pending? true :since-run "r1" :source "runs"})
        text  (render-screen state (:events calm) base-ui (now-of calm 4) [120 40])
        pal   (view/palette theme/default false)]
    (is (= [true (:accent theme/default)]
           [(str/includes? text "↻ addams") (:reboot pal)]))))

(deftest events-run-newest-last-with-the-divider-where-you-left
  (let [rows (view/event-rows (:events calm) base-ui)
        text (render-screen calm base-ui (now-of calm 4) [120 40])]
    (is (= [(:id (last (:events calm))) true true]
           [(:id (last (remove :divider rows)))
            (boolean (some :divider rows))
            (str/includes? text "since you last looked · 13 new")]))))

(deftest the-problems-filter-keeps-only-warnings-and-failures
  (is (every? #(#{"warn" "fail"} (:level %))
              (remove :divider (view/event-rows (:events needs) (assoc base-ui :filter :problems))))))

(deftest consecutive-repeats-collapse
  (let [e    {:id "a" :at "2026-12-03T16:00:00Z" :kind "sweep" :level "ok"
              :subject "sweep" :text "sweep succeeded"}
        rows (view/event-rows [e (assoc e :id "b" :at "2026-12-03T16:01:00Z")
                               (assoc e :id "c" :at "2026-12-03T16:02:00Z")] base-ui)]
    (is (= [[3 "c"]] (mapv (juxt :n :id) rows)))))

(deftest stale-greys-everything-under-the-bar
  (let [text  (render-screen down base-ui (now-of down 42) [120 40])
        pal   (view/palette theme/default true)
        grey  (:muted-foreground theme/default)]
    (is (= [true grey grey grey]
           [(str/includes? text "STALE") (:bad pal) (:ok pal) (:warn pal)]))))

(deftest the-landing-id-and-its-build-are-osc-8-links
  (let [state (update (:state landing) :landing assoc
                      :build {:n 999 :url "https://example.com/builds/999"}
                      :links [{:label "nixbot build #999" :url "https://example.com/builds/999"}])
        now   (now-of landing 4)
        text  (render-screen state (:events landing) base-ui now [120 40])
        db    (assoc (tui/initial-db {:url "http://127.0.0.1:1" :now now :ui base-ui})
                     :state state :events (:events landing))
        urls  (set (links-in (#'view/now-block {:theme theme/default :pal (view/palette theme/default false)
                                                :links? true :tick 0 :agents (:agents state)
                                                :subject-links (:submission-links state) :stale? false :now now}
                                               state base-ui 120)))]
    (is (= [true true]
           [(contains? urls "https://example.com/builds/999")
            (str/includes? text "nixbot #999")]))))

(deftest a-batch-shows-every-member-on-one-pipeline
  (let [l     (get-in landing [:state :landing])
        state (assoc-in (:state landing) [:landing :members]
                        [l {:id "batch-second" :by "casey" :links []} {:id "batch-third" :by "casey" :links []}])
        text  (render-screen state (:events landing) base-ui (now-of landing 4) [120 40])]
    (is (str/includes? text "batch of 3") text)
    (is (str/includes? text "+ batch-second") text)
    (is (str/includes? text "+ batch-third") text)
    (is (not (str/includes? (render-screen landing base-ui (now-of landing 4) [120 40]) "batch of")))))

(deftest a-rejected-landing-links-its-id-and-the-url-in-its-reason
  (let [item  {:id "x" :rule "rejected-mine" :subject "s1" :since nil :links [] :dismissable? true
               :why "rejected: build 549 failed https://ci.example.com/builds/549."}
        state (assoc (:state calm) :needs-you [item]
                     :submission-links {:s1 [{:label "nixbot build #549" :url "https://ci.example.com/builds/549"}]})
        now   (now-of calm 4)
        ui    (assoc base-ui :section :needs :detail? true)
        ctx   {:theme theme/default :pal (view/palette theme/default false)
               :links? true :tick 0 :agents (:agents state)
               :subject-links (:submission-links state) :stale? false :now now}
        row-urls    (set (links-in (#'view/needs-block ctx state ui 120)))
        detail-urls (set (links-in (#'view/detail-panel ctx state [] ui false)))]
    (is (= [true true]
           [(contains? row-urls "https://ci.example.com/builds/549")
            (contains? detail-urls "https://ci.example.com/builds/549")]))))

(deftest the-title-mirrors-the-state
  (is (= ["fleet: 2 need you" "fleet ok" "fleet: starting"]
         [(view/title (:state needs) base-ui (now-of needs 4))
          (view/title (assoc (:state calm) :needs-you []) base-ui (now-of calm 4))
          (view/title nil base-ui (now-of calm 4))])))

(deftest new-alerts-are-the-items-not-yet-alerted
  (let [ids (mapv :id (get-in needs [:state :needs-you]))]
    (is (= [(rest ids) []]
           [(mapv :id (view/new-alerts #{(first ids)} (:state needs)))
            (view/new-alerts (set ids) (:state needs))]))))

(deftest nixbot-unknown-is-neither-ok-nor-down
  (let [text (render-screen calm base-ui (now-of calm 4) [120 40])]
    (is (= [true false false]
           [(str/includes? text "nixbot ?")
            (str/includes? text "nixbot ok")
            (str/includes? text "nixbot DOWN")]))))

(deftest behind-unavailable-is-not-a-count
  (let [state (assoc-in (:state calm) [:fleet 0 :behind]
                        {:n nil :more? false :off-main? nil :error "git ancestry unavailable"})
        ui    (assoc base-ui :section :fleet :detail? true)
        text  (render-screen state (:events calm) ui (now-of calm 4) [120 40])]
    (is (= [true true]
           [(str/includes? text "↓?")
            (str/includes? text "behind main unavailable: git ancestry unavailable")]))))

(deftest a-core-source-down-stales-the-whole-screen-by-name
  (let [state (assoc-in (:state calm) [:sources :ledger :ok?] false)
        text  (render-screen state (:events calm) base-ui (now-of calm 4) [120 40])]
    (is (= [["ledger"] true]
           [(mapv name (:failed (view/stale state base-ui (now-of calm 4))))
            (str/includes? text "STALE — ledger unavailable")]))))

(deftest tower-starting-draws-starting
  (is (str/includes? (render-screen nil [] (assoc base-ui :link {:connected? true}) (now-of calm 4) [80 24])
                     "starting")))

(defn- needs-unavailable [state]
  (assoc-in state [:sources :needs-you] {:ok? false :read-at "2026-12-03T16:40:00Z" :error "deploys unavailable"}))

(deftest needs-you-greys-while-its-sources-are-unavailable
  (let [now     (now-of needs 4)
        held    (needs-unavailable (:state needs))
        clear   (needs-unavailable (assoc (:state calm) :needs-you []))
        text    (render-screen held (:events needs) base-ui now [120 40])
        cleared (render-screen clear (:events calm) base-ui (now-of calm 4) [120 40])]
    (is (= [true true false "fleet: needs you unknown"]
           [(str/includes? text "NEEDS YOU (2) · deploys unavailable")
            (str/includes? cleared "NEEDS YOU unknown · deploys unavailable")
            (str/includes? cleared "ALL CLEAR")
            (view/title clear base-ui (now-of calm 4))]))))

(deftest nixbot-shows-the-age-of-its-probe-and-greys-once-it-is-old
  (let [now   (now-of calm 4)
        probe (fn [ok? minutes]
                (assoc-in (:state calm) [:health :nixbot] {:ok? ok? :as-of (str (.minusSeconds now (* 60 minutes)))}))
        text  (fn [state] (render-screen state (:events calm) base-ui now [120 40]))
        old   (render-screen nixbot-old base-ui (now-of nixbot-old 4) [120 40])]
    (is (= [true true true true false]
           [(str/includes? (text (probe true 10)) "nixbot ok 10m ago")
            (str/includes? (text (probe false 10)) "nixbot DOWN 10m ago")
            (str/includes? (text (probe true 45)) "nixbot ? ok 45m ago")
            (str/includes? old "nixbot ? ok 1h ago")
            (str/includes? old "nixbot ok")]))))

(deftest in-flight-says-why-the-queue-is-paused-and-what-the-runner-reports
  (let [paused (render-screen needs base-ui (now-of needs 4) [120 40])
        state  (assoc-in (:state calm) [:health :runner] {:state "degraded" :detail "push to origin failed"})
        runner (render-screen state (:events calm) base-ui (now-of calm 4) [120 40])]
    (is (= [true true]
           [(str/includes? paused "⏸ queue paused: frozen · frozen for maintenance")
            (str/includes? runner "runner degraded: push to origin failed")]))))

(def ^:private long-why
  (str "activation failed: " (str/join " " (repeat 30 "unit-failed.service")) " END-OF-REASON"))

(deftest long-text-is-cut-in-its-row-and-whole-in-the-detail
  (let [state  (assoc (:state needs) :needs-you [{:id "held/x/r" :rule "held" :subject "x" :why long-why
                                                  :command "deploy release x" :since "2026-12-03T16:40:00Z"}])
        ui     (assoc base-ui :section :needs)
        closed (render-screen state (:events needs) ui (now-of needs 4) [120 40])
        open   (render-screen state (:events needs) (assoc ui :detail? true) (now-of needs 4) [120 40])]
    (is (= [false true true]
           [(str/includes? closed "END-OF-REASON")
            (str/includes? closed "…")
            (str/includes? open "END-OF-REASON")]))))

(deftest a-detail-opens-only-in-the-section-that-has-the-focus
  (let [text (fn [section] (render-screen needs (assoc base-ui :detail? true :section section) (now-of needs 4) [120 40]))]
    (is (= [true false]
           [(str/includes? (text :needs) "land-queue freeze")
            (str/includes? (text :fleet) "land-queue freeze")]))))

(defn- position [lines word]
  (first (keep-indexed (fn [i line] (when-let [col (str/index-of line word)] [i col])) lines)))

(deftest guests-sit-in-the-column-under-their-host
  (doseq [size [[120 40] [80 24]]]
    (let [lines   (str/split-lines (render-screen calm base-ui (now-of calm 4) size))
          [hi hc] (position lines " dewey")
          below   (mapv #(position lines (str " ↳" %)) ["immich-home" "opencloud-home"])]
      (is (= [[(inc hi) hc] [(+ 2 hi) hc]] below) (str size)))))

(defn- quine-hold-event [w]
  (some #(when (re-matches #"hold/quine/.*/held" (:id %)) %) (:events w)))

(deftest at-80x24-an-open-event-detail-shows-its-command
  (let [e    (quine-hold-event needs)
        ui   (assoc base-ui :section :events :filter :problems :paused? true
                    :sel {:events (:id e)} :detail? true)
        text (render-screen needs ui (now-of needs 4) [80 24])]
    (is (str/includes? text (:command e)))))

(deftest at-80x24-an-open-needs-detail-keeps-the-fleet-and-the-log
  (let [held (some #(when (= "held" (:rule %)) %) (get-in needs [:state :needs-you]))
        ui   (assoc base-ui :section :needs :detail? true :sel {:needs (:id held)})
        text (render-screen needs ui (now-of needs 4) [80 24])]
    (is (= [true true true]
           [(str/includes? text "deploy release quine")
            (str/includes? text " ludwig")
            (str/includes? text " EVENTS")]))))

(deftest a-crowded-80x24-dashboard-keeps-the-selected-command-and-footer
  (let [held  (some #(when (= "held" (:rule %)) %) (get-in needs [:state :needs-you]))
        extra (for [i (range 5)]
                {:id (str "extra/" i) :rule "held" :subject (str "host-" i)
                 :why "extra hold reason" :since "2026-12-03T16:40:00Z" :dismissable? false})
        state (update (:state needs) :needs-you into extra)
        ui    (assoc base-ui :section :needs :detail? true :sel {:needs (:id held)})
        text  (render-screen state (:events needs) ui (now-of needs 4) [80 24])]
    (is (= [true true]
           [(str/includes? text "deploy release quine")
            (str/includes? text "q quit")]))))

(deftest a-lost-link-reports-the-age-of-the-cached-data
  (let [as-of (Instant/parse (get-in calm [:state :as-of]))
        ui    (assoc base-ui :link {:connected? false :since (str (.plusSeconds as-of 14))})
        now   (.plusSeconds as-of 22)
        text  (render-screen calm ui now [120 40])]
    (is (= [true "fleet: stale 22s"]
           [(str/includes? text (str "data as of " (subs (str as-of) 11 19) " (22s old)"))
            (view/title (:state calm) ui now)]))))

(deftest events-name-agents-by-their-thread-title-or-a-short-id
  (let [id    "97f51de6-5d28-45fb-8f71-a595bc964a32"
        e     {:id "land/x/0-queued" :at "2026-12-03T16:47:00Z" :kind "land" :level "info"
               :subject "20261203-x" :text (str "submitted by t3 " id) :by (str "t3 " id)}
        ui    (assoc base-ui :section :events :detail? true :sel {:events (:id e)})
        text  (fn [state] (render-screen state (conj (:events calm) e) ui (now-of calm 4) [120 40]))
        named (text (:state calm))
        bare  (text (assoc (:state calm) :agents []))]
    (is (= [[true true false] [true true false]]
           [[(str/includes? named "submitted by fleet queue")
             (str/includes? named "· by fleet queue")
             (str/includes? named id)]
            [(str/includes? bare "submitted by t3 97f51de6")
             (str/includes? bare "· by t3 97f51de6")
             (str/includes? bare id)]]))))

(ns nixcfg.tower.view-test
  (:require
   [babashka.fs :as fs]
   [charm.ansi.sanitize :as san]
   [charm.ansi.width :as width]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.service :as service]
   [nixcfg.tower.view :as view])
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
  (assoc (view/default-ui) :color? false :zone "UTC" :link {:connected? true}
         :looked-at "2026-12-03T16:20:00Z"))

(defn- now-of [world seconds]
  (.plusSeconds (Instant/parse (get-in world [:state :sources :serve :read-at])) seconds))

(defn- plain
  ([world ui now] (san/strip (view/render-string (:state world) (:events world) ui now)))
  ([state events ui now] (san/strip (view/render-string state events ui now))))

(def ^:private golden-worlds
  [["calm" calm 4] ["landing" landing 4] ["needs-you" needs 4] ["stale" down 42] ["nixbot-old" nixbot-old 4]])

(defn- trimmed
  "Returns `text` with the trailing spaces of each line removed: cell padding is invisible, and the
  pre-commit hooks refuse trailing whitespace. Columns before it still must match."
  [text]
  (str/join "\n" (map #(str/replace % #" +$" "") (str/split-lines text))))

(defn- golden [name text]
  (let [file (io/file (io/resource (str "golden/" name ".txt")))
        text (trimmed text)]
    (if (System/getenv "TOWER_UPDATE_GOLDEN")
      (do (spit file (str text "\n")) text)
      (trimmed (str/trim-newline (slurp file))))))

(deftest every-scenario-renders-as-its-golden-at-both-sizes
  (doseq [[name w seconds] golden-worlds
          size              [[120 40] [80 24]]
          :let              [text (trimmed (plain w (assoc base-ui :size size) (now-of w seconds)))]]
    (is (= (golden (str name "-" (first size) "x" (second size)) text) text))))

(deftest no-line-is-wider-than-the-pane-and-the-screen-is-full
  (is (= (vec (for [[_ w s] golden-worlds size [[120 40] [80 24]]] [true (second size)]))
         (vec (for [[_ w s] golden-worlds size [[120 40] [80 24]]]
                (let [lines (view/render (:state w) (:events w)
                                         (assoc base-ui :size size :color? true) (now-of w s))]
                  [(every? #(<= (width/string-width %) (first size)) lines) (count lines)]))))))

(deftest without-colour-there-is-no-sgr
  (is (not (str/includes? (view/render-string (:state needs) (:events needs)
                                              (assoc base-ui :size [120 40]) (now-of needs 4))
                          "\u001b["))))

(deftest all-clear-is-one-dim-line
  (let [state (assoc (:state calm) :needs-you [])
        text  (plain state (:events calm) (assoc base-ui :size [120 40]) (now-of calm 4))]
    (is (= [true false]
           [(str/includes? text "ALL CLEAR · nothing needs you")
            (str/includes? text "NEEDS YOU (")]))))

(deftest a-command-shows-only-in-its-items-detail
  (let [now    (now-of needs 4)
        closed (plain needs (assoc base-ui :size [120 40] :section :needs) now)
        open   (plain needs (assoc base-ui :size [120 40] :section :needs :detail? true) now)]
    (is (= [false true]
           [(str/includes? closed "land-queue freeze") (str/includes? open "land-queue freeze")]))))

(deftest an-open-detail-follows-the-selection
  (let [now  (now-of needs 4)
        held (some #(when (= "held" (:rule %)) %) (get-in needs [:state :needs-you]))
        ui   (assoc base-ui :size [120 40] :section :needs :detail? true :sel {:needs (:id held)})
        text (plain needs ui now)]
    (is (= [true false]
           [(str/includes? text "deploy release quine") (str/includes? text "land-queue freeze")]))))

(deftest the-fleet-is-alphabetical-with-guests-under-their-host
  (let [names (mapv :name (view/fleet-items (:state calm)))]
    (is (= [["addams" "debord" "ward" "dewey" "immich-home" "opencloud-home"] true]
           [(subvec names 0 6)
            (= (sort (map :name (:fleet (:state calm)))) (map :name (:fleet (:state calm))))]))))

(deftest reboot-pending-has-its-own-icon-and-colour
  (let [state   (update-in (:state calm) [:fleet 0 :reboot]
                           merge {:pending? true :since-run "r1" :source "runs"})
        ui      (assoc base-ui :size [120 40])
        text    (plain state (:events calm) ui (now-of calm 4))
        painted (view/render-string state (:events calm) (assoc ui :color? true) (now-of calm 4))]
    (is (= [true true]
           [(str/includes? text "↻ addams") (str/includes? painted "38;5;141")]))))

(deftest events-run-newest-last-with-the-divider-where-you-left
  (let [rows (view/event-rows (:events calm) base-ui)
        text (plain calm (assoc base-ui :size [120 40]) (now-of calm 4))]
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
  (let [painted (view/render-string (:state down) (:events down)
                                    (assoc base-ui :size [120 40] :color? true) (now-of down 42))]
    (is (= [true false false]
           [(str/includes? painted "STALE")
            (str/includes? painted "38;5;203")
            (str/includes? painted "38;5;42m")]))))

(deftest a-url-cut-by-the-wrap-is-not-a-link
  (let [item    {:id "x" :rule "rejected-mine" :subject "s1" :since nil :links [] :dismissable? true
                 :why "rejected: https://ci.example.com/repos/github/owner/fleet-with-a-longer-name/builds/549 and more"}
        painted (view/render-string (assoc (:state calm) :needs-you [item]) []
                                    (assoc base-ui :size [80 24] :color? true :section :needs :detail? true)
                                    (now-of calm 4))]
    (is (not (str/includes? painted "\u001b]8;;https://ci.example.com")))))

(deftest the-landing-id-and-its-build-are-osc-8-links
  (let [state   (update (:state landing) :landing assoc
                        :build {:n 999 :url "https://example.com/builds/999"}
                        :links [{:label "nixbot build #999" :url "https://example.com/builds/999"}])
        painted (view/render-string state (:events landing)
                                    (assoc base-ui :size [120 40] :color? true) (now-of landing 4))]
    (is (= [true true]
           [(str/includes? (str/replace painted #"\u001b\[[0-9;]*m" "")
                           "\u001b]8;;https://example.com/builds/999\u001b\\20261203-agents")
            (str/includes? (san/strip painted) "nixbot #999")]))))

(deftest a-rejected-landing-links-its-id-and-the-url-in-its-reason
  (let [item    {:id "x" :rule "rejected-mine" :subject "s1" :since nil :links [] :dismissable? true
                 :why "rejected: build 549 failed https://ci.example.com/builds/549."}
        state   (assoc (:state calm) :needs-you [item]
                       :submission-links {:s1 [{:label "nixbot build #549" :url "https://ci.example.com/builds/549"}]})
        painted (view/render-string state []
                                    (assoc base-ui :size [120 40] :color? true :section :needs :detail? true)
                                    (now-of calm 4))]
    (is (= [true true]
           [(str/includes? painted "\u001b]8;;https://ci.example.com/builds/549\u001b\\https://ci.example.com/builds/549\u001b]8;;\u001b\\.")
            (str/includes? (str/replace painted #"\u001b\[[0-9;]*m" "") "\u001b]8;;https://ci.example.com/builds/549\u001b\\s1")]))))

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
  (let [text (plain calm (assoc base-ui :size [120 40]) (now-of calm 4))]
    (is (= [true false false]
           [(str/includes? text "nixbot ?") (str/includes? text "nixbot ok")
            (str/includes? text "nixbot DOWN")]))))

(deftest behind-unavailable-is-not-a-count
  (let [state (assoc-in (:state calm) [:fleet 0 :behind]
                        {:n nil :more? false :off-main? nil :error "git ancestry unavailable"})
        ui    (assoc base-ui :size [120 40] :section :fleet :detail? true)
        text  (plain state (:events calm) ui (now-of calm 4))]
    (is (= [true true]
           [(str/includes? text "↓?")
            (str/includes? text "behind main unavailable: git ancestry unavailable")]))))

(deftest a-core-source-down-stales-the-whole-screen-by-name
  (let [state (assoc-in (:state calm) [:sources :ledger :ok?] false)
        text  (plain state (:events calm) (assoc base-ui :size [120 40]) (now-of calm 4))]
    (is (= [["ledger"] true]
           [(mapv name (:failed (view/stale state base-ui (now-of calm 4))))
            (str/includes? text "STALE — ledger unavailable")]))))

(deftest tower-starting-draws-starting
  (is (str/includes? (plain nil [] (assoc base-ui :size [80 24] :link {:connected? true}) (now-of calm 4))
                     "starting")))

(deftest fit-cuts-a-styled-line-to-the-pane
  (is (= 10 (width/string-width (view/fit (str "\u001b[31m" (apply str (repeat 30 "x")) "\u001b[0m") 10)))))

(defn- needs-unavailable [state]
  (assoc-in state [:sources :needs-you] {:ok? false :read-at "2026-12-03T16:40:00Z" :error "deploys unavailable"}))

(deftest needs-you-greys-while-its-sources-are-unavailable
  (let [ui      (assoc base-ui :size [120 40] :color? true)
        now     (now-of needs 4)
        held    (needs-unavailable (:state needs))
        clear   (needs-unavailable (assoc (:state calm) :needs-you []))
        block   (str/join "\n" (subvec (view/render held (:events needs) ui now) 1 4))
        text    (san/strip block)
        cleared (plain clear (:events calm) (assoc base-ui :size [120 40]) (now-of calm 4))]
    (is (= [true false true false true "fleet: needs you unknown"]
           [(str/includes? text "NEEDS YOU (2) · deploys unavailable")
            (str/includes? block "38;5;203")
            (str/includes? cleared "NEEDS YOU unknown · deploys unavailable")
            (str/includes? cleared "ALL CLEAR")
            (str/includes? block "38;5;245")
            (view/title clear base-ui (now-of calm 4))]))))

(deftest nixbot-shows-the-age-of-its-probe-and-greys-once-it-is-old
  (let [now   (now-of calm 4)
        probe (fn [ok? minutes]
                (assoc-in (:state calm) [:health :nixbot] {:ok? ok? :as-of (str (.minusSeconds now (* 60 minutes)))}))
        text  (fn [state] (plain state (:events calm) (assoc base-ui :size [120 40]) now))
        old   (plain (:state nixbot-old) (:events nixbot-old) (assoc base-ui :size [120 40]) (now-of nixbot-old 4))]
    (is (= [true true true true false]
           [(str/includes? (text (probe true 10)) "nixbot ok 10m ago")
            (str/includes? (text (probe false 10)) "nixbot DOWN 10m ago")
            (str/includes? (text (probe true 45)) "nixbot ? ok 45m ago")
            (str/includes? old "nixbot ? ok 1h ago")
            (str/includes? old "nixbot ok")]))))

(deftest in-flight-says-why-the-queue-is-paused-and-what-the-runner-reports
  (let [ui     (assoc base-ui :size [120 40])
        paused (plain needs ui (now-of needs 4))
        state  (assoc-in (:state calm) [:health :runner] {:state "degraded" :detail "push to origin failed"})
        runner (plain state (:events calm) ui (now-of calm 4))]
    (is (= [true true]
           [(str/includes? paused "⏸ queue paused: frozen · frozen for maintenance")
            (str/includes? runner "runner degraded: push to origin failed")]))))

(def ^:private long-why
  (str "activation failed: " (str/join " " (repeat 30 "unit-failed.service")) " END-OF-REASON"))

(deftest long-text-is-cut-in-its-row-and-whole-in-the-detail
  (let [state  (assoc (:state needs) :needs-you [{:id "held/x/r" :rule "held" :subject "x" :why long-why
                                                  :command "deploy release x" :since "2026-12-03T16:40:00Z"}])
        ui     (assoc base-ui :size [120 40] :section :needs)
        closed (plain state (:events needs) ui (now-of needs 4))
        open   (plain state (:events needs) (assoc ui :detail? true) (now-of needs 4))]
    (is (= [false true true]
           [(str/includes? closed "END-OF-REASON") (str/includes? closed "…")
            (str/includes? open "END-OF-REASON")]))))

(deftest a-detail-opens-only-in-the-section-that-has-the-focus
  (let [ui   (assoc base-ui :size [120 40] :detail? true)
        text (fn [section] (plain needs (assoc ui :section section) (now-of needs 4)))]
    (is (= [true false]
           [(str/includes? (text :needs) "land-queue freeze") (str/includes? (text :fleet) "land-queue freeze")]))))

(defn- position [lines word]
  (first (keep-indexed (fn [i line] (when-let [col (str/index-of line word)] [i col])) lines)))

(deftest guests-sit-in-the-column-under-their-host
  (doseq [size [[120 40] [80 24]]]
    (let [lines (str/split-lines (plain calm (assoc base-ui :size size) (now-of calm 4)))
          [hi hc] (position lines " dewey")
          below   (mapv #(position lines (str " ↳" %)) ["immich-home" "opencloud-home"])]
      (is (= [[(inc hi) hc] [(+ 2 hi) hc]] below) (str size)))))

(defn- quine-hold-event [world]
  (some #(when (re-matches #"hold/quine/.*/held" (:id %)) %) (:events world)))

(deftest at-80x24-an-open-event-detail-shows-its-row-and-its-command
  (let [e    (quine-hold-event needs)
        ui   (assoc base-ui :size [80 24] :section :events :filter :problems :paused? true
                    :sel {:events (:id e)} :detail? true)
        text (trimmed (plain needs ui (now-of needs 4)))]
    (is (= [(golden "needs-you-event-detail-80x24" text) true true]
           [text (str/includes? text (:command e))
            (boolean (some #(re-find #"^▸ .*quine +held:" %) (str/split-lines text)))]))))

(deftest at-80x24-an-open-needs-detail-keeps-the-fleet-and-the-log
  (let [held (some #(when (= "held" (:rule %)) %) (get-in needs [:state :needs-you]))
        ui   (assoc base-ui :size [80 24] :section :needs :detail? true :sel {:needs (:id held)})
        text (plain needs ui (now-of needs 4))]
    (is (= [true true true]
           [(str/includes? text "deploy release quine") (str/includes? text " ludwig") (str/includes? text " EVENTS")]))))

(deftest when-the-fixed-rows-overflow-the-screen-scrolls-to-the-open-detail
  (let [e     (quine-hold-event needs)
        ui    (assoc base-ui :size [80 16] :section :events :filter :problems :paused? true
                     :sel {:events (:id e)} :detail? true)
        lines (str/split-lines (plain needs ui (now-of needs 4)))]
    (is (= [16 true true]
           [(count lines) (str/starts-with? (first lines) " TOWER")
            (boolean (some #(str/includes? % (:command e)) lines))]))))

(deftest a-lost-link-reports-the-age-of-the-cached-data
  (let [as-of (Instant/parse (get-in calm [:state :as-of]))
        ui    (assoc base-ui :size [120 40] :link {:connected? false :since (str (.plusSeconds as-of 14))})
        now   (.plusSeconds as-of 22)
        text  (plain calm ui now)]
    (is (= [true "fleet: stale 22s"]
           [(str/includes? text (str "data as of " (subs (str as-of) 11 19) " (22s old)"))
            (view/title (:state calm) ui now)]))))

(deftest events-name-agents-by-their-thread-title-or-a-short-id
  (let [id    "97f51de6-5d28-45fb-8f71-a595bc964a32"
        e     {:id "land/x/0-queued" :at "2026-12-03T16:47:00Z" :kind "land" :level "info"
               :subject "20261203-x" :text (str "submitted by t3 " id) :by (str "t3 " id)}
        ui    (assoc base-ui :size [120 40] :section :events :detail? true :sel {:events (:id e)})
        text  (fn [state] (plain state (conj (:events calm) e) ui (now-of calm 4)))
        named (text (:state calm))
        bare  (text (assoc (:state calm) :agents []))]
    (is (= [[true true false] [true true false]]
           [[(str/includes? named "submitted by fleet queue") (str/includes? named "· by fleet queue")
             (str/includes? named id)]
            [(str/includes? bare "submitted by t3 97f51de6") (str/includes? bare "· by t3 97f51de6")
             (str/includes? bare id)]]))))

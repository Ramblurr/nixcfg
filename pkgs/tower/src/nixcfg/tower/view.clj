(ns nixcfg.tower.view
  "Pure Bramble and Briar view for the tower dashboard.

  `(view db)` returns Bramble hiccup for the Briar app state `db`:

  ```clojure
  {:state  <fleet state or nil>
   :events [<event> ...]
   :now    <Instant>
   :theme  <Briar theme map>
   :ui     {:section         :now
            :sel             {:needs nil :now nil :fleet nil :events nil}
            :detail?         false
            :filter          :all
            :paused?         false
            :looked-at       nil
            :alerted         #{}
            :pending-dismiss #{}
            :tick            0
            :links?          true
            :zone            nil
            :link            {:connected? false :since nil :last-msg nil}
            :stale-after     {:serve 35 :runner 30 :sweeps 180}}}
  ```

  A nil `:state` means tower has not finished its first tick. Selections hold
  item ids, so a selection stays on its item when the lists under it change."
  (:require
   [clojure.string :as str]
   [nixcfg.deploy.human :as human]
   [nixcfg.tower.derive :as derive]
   [ol.briar.theme :as theme]
   [ol.tendril.cell :as cell])
  (:import
   [java.time Duration Instant ZoneId]
   [java.time.format DateTimeFormatter]))

(def spinner ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])

(def filters
  "The event filters, in the order `f` cycles them."
  [:all :problems :land :deploy])

(def sections
  "The sections, in the order Tab moves through them."
  [:needs :now :fleet :events])

(def core-sources
  "The sources most of the screen is drawn from. Any of them unavailable makes
  the screen stale; the rest stale only what they feed."
  [:serve :ledger :deploys :runs])

(def nixbot-fresh-seconds
  "How old the land queue's probe of nixbot may be before its answer no longer
  says nixbot's health."
  (* 30 60))

(defn default-ui
  "Returns a fresh `ui` value."
  []
  {:section         :now
   :sel             {:needs nil :now nil :fleet nil :events nil}
   :detail?         false
   :filter          :all
   :paused?         false
   :looked-at       nil
   :alerted         #{}
   :pending-dismiss #{}
   :tick            0
   :links?          true
   :zone            nil
   :link            {:connected? false :since nil :last-msg nil}
   :stale-after     {:serve 35 :runner 30 :sweeps 180}})

(def ^:private ansi-pattern #"\u001b(?:\[[0-?]*[ -/]*[@-~]|\][^\u0007\u001b]*(?:\u0007|\u001b\\)|[@-Z\\-_])")

(defn clean
  "Returns `text` safe to draw: no escape sequences, no control characters, one line."
  [text]
  (-> (str text)
      (str/replace ansi-pattern "")
      (str/replace #"[\x00-\x1f\x7f-\x9f]" " ")))

(defn trunc
  "Returns plain `text` cut to `w` cells with an ellipsis."
  [text w]
  (let [s (clean text)]
    (cond
      (<= w 0) ""
      (<= (cell/cell-len s) w) s
      (= w 1) "…"
      :else (str (str/trimr (cell/set-cell-size s (dec w))) "…"))))

(defn field
  "Returns plain `text` cut and padded to exactly `w` cells."
  [text w]
  (if (<= w 0) "" (cell/set-cell-size (trunc text w) w)))

(defn- zone [ui]
  (if (:zone ui) (ZoneId/of (:zone ui)) (ZoneId/systemDefault)))

(defn- clock [fmt ui instant]
  (when instant (.format (.withZone (DateTimeFormatter/ofPattern fmt) (zone ui)) instant)))

(defn- seconds-between [from to]
  (when (and from to) (max 0 (.getSeconds (Duration/between from to)))))

(defn dur
  "Returns the span from instant `from` to instant `to` as `45s`, `2m05s` or `1h03m`."
  [from to]
  (let [s (seconds-between from to)]
    (when s
      (cond
        (>= s 3600) (format "%dh%02dm" (quot s 3600) (quot (rem s 3600) 60))
        (>= s 60)   (format "%dm%02ds" (quot s 60) (rem s 60))
        :else       (str s "s")))))

(defn short-age
  "Returns the span from instant `from` to instant `to` as one count and unit: `5s`, `3m`, `2h`, `4d`."
  [from to]
  (let [s (seconds-between from to)]
    (when s
      (cond
        (< s 60)    (str s "s")
        (< s 3600)  (str (quot s 60) "m")
        (< s 86400) (str (quot s 3600) "h")
        :else       (str (quot s 86400) "d")))))

(defn- ago [ctx at]
  (human/age (:now ctx) (human/instant at)))

;; Domain queries

(defn stale
  "Returns why what is on screen is stale, or nil when it is live:
  `{:what :failed :as-of :age}` where `:what` is the words for the bar,
  `:failed` names the sources down, and `:age` is seconds."
  [state ui ^Instant now]
  (let [after      (:stale-after ui)
        serve      (get-in state [:sources :serve])
        serve-read (human/instant (:read-at serve))
        age        (seconds-between serve-read now)
        failed     (vec (filter #(false? (get-in state [:sources % :ok?])) core-sources))
        last-good  (first (sort (keep #(human/instant (get-in state [:sources % :read-at])) failed)))]
    (cond
      (and (nil? state) (get-in ui [:link :since]))
      {:what   "tower not answering"
       :failed []
       :as-of  (human/instant (get-in ui [:link :since]))
       :age    (seconds-between (human/instant (get-in ui [:link :since])) now)}

      (and state (not (get-in ui [:link :connected?])) (get-in ui [:link :since]))
      (let [as-of (or (human/instant (:as-of state)) (human/instant (get-in ui [:link :since])))]
        {:what "tower not answering" :failed [] :as-of as-of :age (seconds-between as-of now)})

      (and state (seq failed))
      {:what   (str (str/join ", " (map name failed)) " unavailable")
       :failed failed
       :as-of  (or last-good serve-read)
       :age    (seconds-between (or last-good serve-read) now)}

      (and state age (> age (:serve after 15)))
      {:what "serve reads have stopped" :failed [:serve] :as-of serve-read :age age})))

(defn- source-stale? [state ui now k]
  (let [s    (get-in state [:sources k])
        age  (seconds-between (human/instant (:read-at s)) now)
        wait (get-in ui [:stale-after k])]
    (boolean (and s (or (false? (:ok? s)) (and wait age (> age wait)))))))

(defn needs-items
  "Returns the needs-you items of `state` that `ui` shows: dismissed ones still in flight are out."
  [state ui]
  (vec (remove #((:pending-dismiss ui) (:id %)) (:needs-you state))))

(defn now-items
  "Returns what is in flight in `state`: the landing, the deploys, then the waiting list."
  [state]
  (vec (concat (when-let [l (:landing state)] [{:kind "landing" :id (str "landing/" (:id l)) :data l}])
               (for [d (:deploys state)] {:kind "deploy" :id (str "deploy/" (:run d)) :data d})
               (for [w (:waiting state)] {:kind "waiting" :id (str "waiting/" (:id w)) :data w}))))

(defn fleet-items
  "Returns every machine of `state` in screen order: hosts in name order, each guest under its host."
  [state]
  (vec (mapcat (fn [h] (cons (dissoc h :guests) (map #(assoc % :host (:name h)) (:guests h))))
               (:fleet state))))

(defn- problem? [e] (#{"warn" "fail"} (:level e)))

(def ^:private filter-kinds {:land #{"land" "queue"} :deploy #{"deploy"}})

(defn event-rows
  "Returns the event rows `ui` shows: filtered, consecutive repeats collapsed to
  `×n`, and the since-you-last-looked divider as a row of its own where the mark falls."
  [events ui]
  (let [kept      (case (:filter ui)
                    :problems       (filter problem? events)
                    (:land :deploy) (filter #((filter-kinds (:filter ui)) (:kind %)) events)
                    events)
        collapsed (reduce (fn [rows e]
                            (let [last-row (peek rows)]
                              (if (and last-row (= [(:kind last-row) (:subject last-row) (:text last-row)]
                                                   [(:kind e) (:subject e) (:text e)]))
                                (assoc rows (dec (count rows)) (assoc e :n (inc (:n last-row 1))))
                                (conj rows (assoc e :n 1)))))
                          [] kept)
        looked    (human/instant (:looked-at ui))
        at        (when looked
                    (first (keep-indexed (fn [i r] (when (.isAfter (human/instant (:at r)) looked) i))
                                         collapsed)))]
    (if (and at (pos? at))
      (vec (concat (subvec collapsed 0 at)
                   [{:divider true :new (- (count collapsed) at)}]
                   (subvec collapsed at)))
      collapsed)))

(defn items
  "Returns the selectable items of each section: `{:needs :now :fleet :events}`."
  [state events ui]
  {:needs  (needs-items state ui)
   :now    (now-items state)
   :fleet  (fleet-items state)
   :events (vec (remove :divider (event-rows events ui)))})

(defn live-sections
  "Returns the sections that hold an item, in Tab order. The fleet and the log always hold a place."
  [state events ui]
  (let [m (items state events ui)]
    (vec (filter #(or (#{:fleet :events} %) (seq (m %))) sections))))

(defn selected
  "Returns the selected item of `section` and its index as `[item index]`, or nil.
  A missing id selects the first item, and for `:events` the newest unless paused."
  [section coll ui]
  (when (seq coll)
    (let [id    (get-in ui [:sel section])
          id-of (if (= :fleet section) :name :id)
          idx   (or (first (keep-indexed (fn [i x] (when (= id (id-of x)) i)) coll))
                    (if (and (= :events section) (not (:paused? ui))) (dec (count coll)) 0))]
      [(nth coll idx) idx])))

(defn new-alerts
  "Returns the needs-you items of `state` whose id is not in `alerted`."
  [alerted state]
  (vec (remove #(contains? alerted (:id %)) (:needs-you state))))

(defn needs-unknown?
  "Returns whether the sources the needs-you rules read are unavailable."
  [state]
  (false? (get-in state [:sources :needs-you :ok?])))

(defn title
  "Returns the terminal title for `state` under `ui` at `now`: readable from across the room."
  [state ui now]
  (let [n          (count (needs-items state ui))
        stale-info (stale state ui now)]
    (cond
      stale-info             (str "fleet: stale " (or (dur (:as-of stale-info) now) ""))
      (nil? state)           "fleet: starting"
      (pos? n)               (str "fleet: " n (if (= 1 n) " needs you" " need you"))
      (needs-unknown? state) "fleet: needs you unknown"
      :else                  "fleet ok")))

(defn fleet-columns
  "Returns `machines`, in screen order, as at most `cols` columns of the fewest
  rows that keep each host and its guests in one column, so guests sit under
  their host. Columns read top to bottom, left to right."
  [machines cols]
  (let [groups (reduce (fn [gs m]
                         (if (and (:host m) (seq gs))
                           (conj (pop gs) (conj (peek gs) m))
                           (conj gs [m])))
                       [] machines)
        pack   (fn [height]
                 (reduce (fn [columns g]
                           (if (and (seq columns) (<= (+ (count (peek columns)) (count g)) height))
                             (conj (pop columns) (into (peek columns) g))
                             (conj columns g)))
                         [] groups))]
    (loop [height (max 1 (long (Math/ceil (/ (count machines) (double cols)))))]
      (let [columns (pack height)]
        (if (or (and (<= (count columns) cols) (every? #(<= (count %) height) columns))
                (>= height (count machines)))
          columns
          (recur (inc height)))))))

;; Colors & styling

(defn palette
  "Returns the semantic colors for `theme` under `stale?`. Under staleness every
  semantic color collapses to muted grey."
  [th stale?]
  (let [th   (or th theme/terminal)
        grey (:muted-foreground th)]
    (if stale?
      {:fg     grey
       :dim    grey
       :faint  (:border th)
       :ok     grey
       :bad    grey
       :warn   grey
       :info   grey
       :reboot grey
       :grey   grey
       :border (:border th)
       :bg     (:background th)
       :surface (:surface th)}
      {:fg      (:foreground th)
       :dim     (:muted-foreground th)
       :faint   (:border th)
       :ok      [72 213 151]
       :bad     (:destructive th)
       :warn    (:warning th)
       :info    (:primary th)
       :reboot  (:accent th)
       :grey    grey
       :border  (:border th)
       :bg      (:background th)
       :surface (:surface th)})))

(defn- fg [ctx color]
  (get (:pal ctx) color (:fg (:pal ctx))))

(defn- span
  ([ctx color text]
   [:text {:style {:fg (fg ctx color)}} (str text)])
  ([ctx color text opts]
   [:text {:style (merge {:fg (fg ctx color)} opts)} (str text)]))

(defn- linked
  "Returns a text or link span for `text` pointing to `url` when links are enabled
  and `url` is an http(s) URL."
  [ctx url text style]
  (let [text (str text)]
    (if (and (:links? ctx) url (str/starts-with? url "http"))
      [:text {:link (clean url) :style style} text]
      [:text {:style style} text])))

(defn- spin [ctx]
  (if (:stale? ctx) "◌" (nth spinner (mod (:tick ctx) (count spinner)))))

(defn- interpose-sep [ctx sep parts]
  (let [parts (remove nil? parts)]
    (vec (interpose (span ctx :faint sep) parts))))

;; Entity formatting helpers

(defn- subject-links [ctx subject]
  (let [m (:subject-links ctx)]
    (or (get m subject) (get m (keyword (str subject))))))

(defn- subject-url [ctx subject]
  (:url (first (subject-links ctx subject))))

(defn- agent-span
  "Returns a hiccup span for who acts: an agent by its thread title linked to
  the thread, else the bare label."
  [ctx label agent]
  (cond
    (:title agent)
    (linked ctx (:url agent) (trunc (:title agent) 28) {:fg (fg ctx :fg)})

    (:id agent)
    (linked ctx (:url agent) (str "t3 " (subs (:id agent) 0 (min 8 (count (:id agent))))) {:fg (fg ctx :fg)})

    :else
    (span ctx :fg (clean (or label "?")))))

(defn- agent-plain [label agent]
  (cond
    (:title agent) (trunc (:title agent) 28)
    (:id agent)    (str "t3 " (subs (:id agent) 0 (min 8 (count (:id agent)))))
    :else          (clean (or label "?"))))

(defn- event-agent [ctx e]
  (when-let [id (derive/thread-id (:by e))]
    (or (some #(when (= id (:id %)) %) (:agents ctx)) {:id id})))

(defn- event-text [ctx e]
  (let [agent (event-agent ctx e)]
    (cond-> (str (:text e))
      agent (str/replace (:by e) (agent-plain (:by e) agent)))))

(def ^:private url-pattern #"https?://[^\s…]+[^\s….,;:)]")

(defn- text-with-links
  "Returns a `:text` node with `:wrap :word` whose http(s) URLs are real OSC 8 links."
  [ctx text style]
  (let [s       (clean text)
        matcher (re-matcher url-pattern s)
        parts   (loop [pos 0 out []]
                  (if (.find matcher)
                    (let [start (.start matcher)
                          end   (.end matcher)
                          url   (.group matcher)]
                      (recur end
                             (cond-> out
                               (> start pos) (conj (subs s pos start))
                               true          (conj (linked ctx url url (assoc style :fg (fg ctx :info)))))))
                    (cond-> out
                      (< pos (count s)) (conj (subs s pos)))))]
    (into [:text {:wrap :word :style style}] (if (seq parts) parts [""]))))

;; Shared UI building blocks

(defn- rule [ctx w]
  [:text {:height 1 :shrink 0 :wrap :none :style {:fg (fg ctx :faint)}}
   (apply str (repeat (max 1 w) "━"))])

(defn- marker [ctx ui section selected?]
  (if selected?
    (let [active? (= section (:section ui))]
      (span ctx (if active? :warn :dim) "▸" (when active? {:bold true})))
    " "))

(defn- section-header [ctx ui title-text section & hints]
  (let [active? (= section (:section ui))
        hints   (remove nil? hints)]
    (into [:hstack {:height 1 :shrink 0 :main-axis-size :min :gap 1}
           [:text {:wrap :none :style {:fg (if active? (fg ctx :info) (fg ctx :fg)) :bold true}}
            (str " " title-text)]]
          (when (seq hints)
            [(into [:text {:wrap :none}]
                   (into ["  "] (interpose-sep ctx " · " hints)))]))))

;; Top bar

(defn- top-bar [ctx ui now stale-info]
  (if stale-info
    [:box {:id :stale-bar :height 1 :shrink 0}
     [:text {:wrap :none :style {:fg (fg ctx :warn) :bold true}}
      (str " STALE — " (:what stale-info)
           " · data as of " (or (clock "HH:mm:ss" ui (:as-of stale-info)) "?")
           " (" (or (dur (:as-of stale-info) now) "?") " old)"
           " · nothing below is live")]]
    [:hstack {:id :top-bar :height 1 :shrink 0 :main-axis-size :max}
     [:text {:wrap :none}
      " "
      [:text {:style {:fg (fg ctx :fg) :bold true}} "TOWER"]
      [:text {:style {:fg (fg ctx :faint)}} "  land queue · deploys · fleet · read-only"]]
     [:flexible {:flex 1} [:box]]
     [:text {:wrap :none :style {:fg (fg ctx :dim)}}
      (str (or (clock "HH:mm:ss" ui now) "") " ")]]))

;; NEEDS YOU

(defn- needs-row [ctx ui item selected? w]
  (let [subject-w (min 26 (max 10 (quot w 4)))
        age       (or (short-age (human/instant (:since item)) (:now ctx)) "")
        why-w     (max 0 (- w subject-w 10 (count age)))]
    [:box {:id      [:needs (:id item)]
           :height  1
           :shrink  0
           :pointer :pointer
           :on      {:click [:tower/select :needs (:id item)]}}
     [:text {:wrap :none}
      "  "
      (marker ctx ui :needs selected?)
      " "
      (span ctx :bad "✗ ")
      (linked ctx (subject-url ctx (:subject item))
              (field (:subject item) subject-w)
              {:fg (fg ctx :fg) :bold true})
      " "
      (span ctx :fg (trunc (:why item) why-w))
      (span ctx :faint (str "  " age))]]))

(defn- needs-block [ctx state ui w]
  (let [items    (needs-items state ui)
        unknown? (needs-unknown? state)
        source   (get-in state [:sources :needs-you])
        ctx      (cond-> ctx unknown? (assoc :stale? true :pal (palette (:theme ctx) true)))
        why-down (when unknown?
                   (span ctx :grey (str " · " (clean (:error source))
                                        " · last known " (or (ago ctx (:read-at source)) "?"))))
        w        (max 20 w)]
    (cond
      (and (empty? items) unknown?)
      [:text {:id :needs-header :height 1 :shrink 0 :wrap :none}
       " " (span ctx :grey "NEEDS YOU unknown" {:bold true}) why-down]

      (empty? items)
      [:text {:id :needs-header :height 1 :shrink 0 :wrap :none}
       " " (span ctx :dim "ALL CLEAR") (span ctx :faint " · nothing needs you")]

      :else
      (let [[sel] (selected :needs items ui)]
        (into [:vstack {:id :needs-section :shrink 0 :main-axis-size :min}
               [:text {:id :needs-header :height 1 :shrink 0 :wrap :none}
                " " (span ctx :bad (str "NEEDS YOU (" (count items) ")") {:bold true}) why-down]]
              (map #(needs-row ctx ui % (= % sel) w) items))))))

;; Health bar

(defn- health-age [ctx w at]
  (if (>= w 95) (ago ctx at) (short-age (human/instant at) (:now ctx))))

(defn- health-bar [ctx state ui now w]
  (let [w             (max 20 w)
        wide?         (>= w 95)
        {:keys [queue runner nixbot serve sweep main]} (:health state)
        runner-stale? (source-stale? state ui now :runner)
        queue-part    (cond
                        (:paused queue)
                        (span ctx :warn (str "queue PAUSED " (clean (get-in queue [:paused :reason])) " "
                                             (or (health-age ctx w (get-in queue [:paused :since])) ""))
                              {:bold true})
                        (or (:promoting? queue) (:landing state))
                        (span ctx :fg "queue running")
                        :else
                        (span ctx :dim "queue idle"))
        runner-part   (cond
                        runner-stale?                (span ctx :grey (str "runner " (clean (:state runner)) " (stale)"))
                        (:held? runner)              (span ctx :bad "runner held" {:bold true})
                        (= "degraded" (:state runner)) (span ctx :bad "runner degraded" {:bold true})
                        :else                        (span ctx :dim (str "runner " (clean (or (:state runner) "?")))))
        nixbot-age    (some->> (:as-of nixbot) (health-age ctx w))
        nixbot-old?   (or (nil? nixbot-age)
                          (false? (get-in state [:sources :nixbot :ok?]))
                          (> (seconds-between (human/instant (:as-of nixbot)) (:now ctx)) nixbot-fresh-seconds))
        nixbot-part   (cond
                        (nil? nixbot-age)      (span ctx :grey "nixbot ?")
                        nixbot-old?            (span ctx :grey (str "nixbot ? "
                                                                    (case (:ok? nixbot) true "ok " false "down " "")
                                                                    nixbot-age))
                        (false? (:ok? nixbot)) (span ctx :bad (str "nixbot DOWN " nixbot-age) {:bold true})
                        (true? (:ok? nixbot))  (span ctx :dim (str "nixbot ok " nixbot-age))
                        :else                  (span ctx :grey (str "nixbot ? " nixbot-age)))
        serve-part    (if (:ok? serve)
                        (span ctx :dim (str "serve ok" (when (and (:ms serve) wide?) (str " " (:ms serve) "ms"))))
                        (span ctx :bad "serve DOWN" {:bold true}))
        sweep-part    (when sweep
                        (let [stale? (source-stale? state ui now :sweeps)]
                          [:text
                           (when-not (= "succeeded" (:status sweep)) (span ctx :bad "✗ "))
                           (span ctx (if stale? :grey :dim)
                                 (str "sweep " (or (health-age ctx w (:at sweep)) "?")
                                      (when stale? " (stale)")))]))
        main-part     (when (and (:private main) wide?)
                        [:text (span ctx :dim "main @ ") (span ctx :info (subs (:private main) 0 7))])
        as-of-part    (span ctx :dim (str "as of " (or (some-> (seconds-between (human/instant (:as-of state)) now)
                                                               (str "s")) "?")
                                          (when wide? " ago")))
        stale-parts   (vec (filter #(and (false? (get-in state [:sources % :ok?]))
                                         (not (contains? (set (concat core-sources [:runner :sweeps])) %)))
                                   [:land-run :logs :main :git :inventory :boots :t3 :connects :builds]))
        stale-part    (when (seq stale-parts)
                        (span ctx :grey (str "stale " (str/join " " (map name stale-parts)))))
        parts         (remove nil? [queue-part runner-part nixbot-part serve-part sweep-part
                                    main-part stale-part as-of-part])]
    (into [:text {:id :health-bar :height 1 :shrink 0 :wrap :none} " "]
          (interpose-sep ctx (if wide? " · " "·") parts))))

;; IN FLIGHT

(defn- stage-span [ctx w {:keys [stage status started finished]} landing]
  (let [build  (:build landing)
        label  (str stage (when (and (= "nixbot" stage) (:n build)) (str " #" (:n build))))
        url    (when (= "nixbot" stage) (:url build))]
    (case status
      "ok"      (span ctx :dim (str label " ✓"
                                    (when (> w 110)
                                      (some-> (dur (human/instant started) (human/instant finished))
                                              (#(str " " %))))))
      "running" (let [inner (str "[" label " " (spin ctx) " "
                                 (or (dur (human/instant started) (:now ctx)) "") "]")]
                  (linked ctx url inner {:fg (fg ctx :warn) :bold true}))
      "failed"  (span ctx :bad (str label " ✗") {:bold true})
      "skipped" (span ctx :faint (str label " –"))
      (span ctx :faint label))))

(defn- landing-view [ctx ui item selected? w]
  (let [l (:data item)]
    (into
     [:vstack {:id      [:now (:id item)]
               :main-axis-size :min
               :pointer :pointer
               :on      {:click [:tower/select :now (:id item)]}}
      [:text {:wrap :none}
       "  "
       (marker ctx ui :now selected?)
       " "
       (span ctx :warn (spin ctx))
       " "
       (linked ctx (:url (first (:links l)))
               (trunc (:id l) 34)
               (cond-> {:fg (fg ctx :fg)} selected? (assoc :bold true)))
       "  "
       (span ctx :dim "by ")
       (agent-span ctx (:by l) (:agent l))
       (span ctx :dim (str " · elapsed " (or (dur (human/instant (:started l)) (:now ctx)) "?")
                           (when (and (:attempt l) (> (:attempt l) 1))
                             (str " · attempt " (:attempt l)))
                           (when (next (:members l))
                             (str " · batch of " (count (:members l))))))]]
     (concat
      ;; The other members of its batch, which land with it on one build.
      (for [m (rest (:members l))]
        [:text {:wrap :none}
         "      "
         (span ctx :faint "+ ")
         (linked ctx (:url (first (:links m))) (trunc (:id m) 34) {:fg (fg ctx :fg)})
         "  "
         (span ctx :dim "by ")
         (agent-span ctx (:by m) (:agent m))])
      [(into [:text {:wrap :none} "      "]
             (interpose-sep ctx " › " (map #(stage-span ctx w % l) (:stages l))))]))))

(defn- deploy-view [ctx ui item selected? w]
  (let [d      (:data item)
        text-w (max 1 (- w 18))]
    (into [:vstack {:id      [:now (:id item)]
                    :main-axis-size :min
                    :pointer :pointer
                    :on      {:click [:tower/select :now (:id item)]}}
           [:text {:wrap :none}
            "  "
            (marker ctx ui :now selected?)
            " "
            (span ctx :warn (spin ctx))
            " "
            (span ctx :fg (field (:target d) 18) (when selected? {:bold true}))
            (span ctx :dim (str (clean (:action d)) " · " (clean (or (:reached d) "started")) " · "
                                (or (dur (human/instant (:started d)) (:now ctx)) "?") " · by "))
            (agent-span ctx (get-in d [:by :label]) (:agent d))]]
          (when selected?
            (for [line (take-last 4 (:lines d))]
              [:text {:wrap :none}
               "      "
               (span ctx :faint "| ")
               (span ctx :dim (str (field (:label line) 9) " " (trunc (:text line) text-w)))])))))

(defn- waiting-view [ctx ui item selected?]
  (let [w (:data item)]
    [:box {:id      [:now (:id item)]
           :height  1
           :shrink  0
           :pointer :pointer
           :on      {:click [:tower/select :now (:id item)]}}
     [:text {:wrap :none}
      "  "
      (marker ctx ui :now selected?)
      " "
      (span ctx :faint "·")
      " "
      (span ctx :dim (str (clean (:state w)) " "))
      (linked ctx (:url (first (:links w))) (trunc (:id w) 34) {:fg (fg ctx :fg)})
      "  "
      (span ctx :dim "by ")
      (agent-span ctx (:by w) (:agent w))
      (span ctx :faint (str "  " (or (ago ctx (:since w)) "")))]]))

(defn- now-block [ctx state ui w]
  (let [w     (max 20 w)
        items (now-items state)
        [sel] (selected :now items ui)]
    (into [:vstack {:id :now-section :shrink 0 :main-axis-size :min}
           (section-header ctx ui "IN FLIGHT" :now
                           (when (:landing state) (span ctx :faint "one landing at a time"))
                           (when (seq (:waiting state)) (span ctx :faint (str (count (:waiting state)) " waiting")))
                           (when (seq (:deploys state)) (span ctx :faint (str (count (:deploys state)) " deploying"))))]
          (concat
           (when-let [{:keys [reason detail]} (get-in state [:health :queue :paused])]
             [[:text {:wrap :none}
               "   "
               (span ctx :warn (str "⏸ queue paused: " (trunc reason 24)) {:bold true})
               (when detail (span ctx :warn (str " · " (trunc detail (max 0 (- w 48))))))]])
           (when-let [detail (get-in state [:health :runner :detail])]
             [[:text {:wrap :none}
               "   "
               (span ctx :dim (str "runner " (trunc (get-in state [:health :runner :state]) 12) ": "
                                   (trunc detail (max 0 (- w 30)))))]])
           (if (empty? items)
             [[:text {:wrap :none} "   " (span ctx :dim "nothing in flight")]]
             (map (fn [item]
                    (case (:kind item)
                      "landing" (landing-view ctx ui item (= item sel) w)
                      "deploy"  (deploy-view ctx ui item (= item sel) w)
                      (waiting-view ctx ui item (= item sel))))
                  items))))))

;; FLEET

(defn- machine-status [m]
  (cond
    (:hold m)                                                                   ["✗" :bad]
    (:deploying? m)                                                             [:spin :warn]
    (get-in m [:reboot :pending?])                                              ["↻" :reboot]
    (nil? (:last m))                                                            ["·" :faint]
    (= "succeeded" (get-in m [:last :outcome]))                                 ["✓" :ok]
    (#{"failed" "failed-before-activation" "unknown"} (get-in m [:last :outcome])) ["✗" :bad]
    :else                                                                       ["?" :warn]))

(defn- machine-suffix [ctx m]
  (let [behind (:behind m)
        parts  (cond-> []
                 (:hold m) (conj "HELD")
                 (and (:last m) (not (:hold m)))
                 (conj (short-age (human/instant (get-in m [:last :at])) (:now ctx)))
                 (and (get-in m [:reboot :pending?]) (or (:hold m) (:deploying? m)))
                 (conj "↻")
                 (:error behind) (conj "↓?")
                 (:off-main? behind) (conj "off main")
                 (and behind (not (:error behind)) (not (:off-main? behind)) (pos? (:n behind 0)))
                 (conj (str "↓" (:n behind) (when (:more? behind) "+"))))]
    (when (seq parts) (str " " (str/join " " parts)))))

(defn- fleet-cell [ctx ui m cell-w selected?]
  (let [[icon color] (machine-status m)
        icon         (if (= :spin icon) (spin ctx) icon)
        suffix       (or (machine-suffix ctx m) "")
        label        (str (when (:host m) "↳") (clean (:name m)))
        name-w       (max 0 (- cell-w 3 (cell/cell-len suffix)))
        suffix-color (cond
                       (:hold m)                        :bad
                       (get-in m [:reboot :pending?])   :reboot
                       (get-in m [:behind :error])      :grey
                       (pos? (get-in m [:behind :n] 0)) :warn
                       :else                            :faint)]
    [:box {:id      [:fleet (:name m)]
           :width   cell-w
           :height  1
           :shrink  0
           :pointer :pointer
           :on      {:click [:tower/select :fleet (:name m)]}}
     [:text {:wrap :none}
      (marker ctx ui :fleet selected?)
      (span ctx color icon)
      " "
      (span ctx :fg (field label name-w) (when selected? {:bold true}))
      (span ctx suffix-color suffix (when (:hold m) {:bold true}))]]))

(defn- fleet-block [ctx state ui w]
  (let [w        (max 20 w)
        machines (fleet-items state)
        [sel]    (selected :fleet machines ui)
        cols     (max 1 (min 4 (quot (dec w) 26)))
        cell-w   (max 18 (quot (- w 2) cols))
        columns  (fleet-columns machines cols)]
    [:vstack {:id :fleet-section :shrink 0 :main-axis-size :min}
     (section-header ctx ui "FLEET" :fleet
                     (span ctx :faint (str (count machines) " machines, alphabetical"))
                     (span ctx :faint "↳ guest")
                     (span ctx :faint "✓ age of last deploy")
                     (span ctx :faint "↓n behind main")
                     (span ctx :faint "↻ reboot pending"))
     (into [:hstack {:main-axis-size :min :gap 1 :padding {:left 1}}]
           (for [col columns]
             (into [:vstack {:main-axis-size :min}]
                   (map #(fleet-cell ctx ui % (dec cell-w) (= % sel)) col))))]))

;; EVENTS

(defn- event-row-view [ctx ui row selected? w]
  (if (:divider row)
    [:text {:wrap :none :style {:fg (fg ctx :warn)}}
     (trunc (str "  ━━ since you last looked · " (:new row) " new "
                 (apply str (repeat 24 "━"))) w)]
    (let [subject-w  (if (>= w 110) 30 20)
          kind-color (case (:level row) "ok" :ok "fail" :bad "warn" :warn :info)
          text       (str (event-text ctx row) (when (> (:n row 1) 1) (str " ×" (:n row))))
          age-text   (when (>= w 100) (or (ago ctx (:at row)) ""))
          text-w     (max 0 (- w subject-w 20 (if age-text (+ 2 (count age-text)) 0)))
          text-color (case (:level row) "fail" :bad "warn" :warn "ok" :fg :dim)]
      [:box {:id      [:events (:id row)]
             :height  1
             :shrink  0
             :pointer :pointer
             :on      {:click [:tower/select :events (:id row)]}}
       [:text {:wrap :none}
        (if selected? [:text (marker ctx ui :events true) " "] "  ")
        (span ctx :dim (or (clock "HH:mm:ss" ui (human/instant (:at row))) "??:??:??"))
        "  "
        (span ctx kind-color (field (:kind row) 6) (when (#{"fail" "warn"} (:level row)) {:bold true}))
        " "
        (if (= "land" (:kind row))
          (linked ctx (subject-url ctx (:subject row)) (field (:subject row) subject-w) {:fg (fg ctx :fg)})
          (span ctx :fg (field (:subject row) subject-w)))
        " "
        (span ctx text-color (trunc text text-w) (when (= "fail" (:level row)) {:bold true}))
        (when age-text (span ctx :faint (str "  " age-text)))]])))

(defn- events-sized [ctx events ui {:keys [max-width max-height]}]
  (let [w       (max 20 max-width)
        budget  (max 0 (dec (if (< max-height Integer/MAX_VALUE) max-height 12)))
        rows    (event-rows events ui)
        plain   (vec (remove :divider rows))
        [sel]   (selected :events plain ui)
        end     (if (and (:paused? ui) sel)
                  (inc (first (keep-indexed (fn [i r] (when (= (:id sel) (:id r)) i)) rows)))
                  (count rows))
        start   (max 0 (- end budget))
        visible (subvec rows start end)
        below   (when (:paused? ui) (count (remove :divider (subvec rows end))))]
    (into [:vstack {:id :events-section :grow 1}
           [:hstack {:height 1 :shrink 0 :main-axis-size :min :gap 1}
            [:text {:wrap  :none
                    :style {:fg (if (= :events (:section ui)) (fg ctx :info) (fg ctx :fg)) :bold true}}
             " EVENTS"]
            [:text {:id      :events-filter
                    :wrap    :none
                    :pointer :pointer
                    :on      {:click [:tower/cycle-filter :force]}
                    :style   {:fg (fg ctx :faint)}}
             (str "  filter: " (name (:filter ui)))]
            (when (:paused? ui)
              [:text {:id      :events-resume
                      :wrap    :none
                      :pointer :pointer
                      :on      {:click [:tower/resume-tail :force]}
                      :style   {:fg (fg ctx :warn)}}
               (str " · ⏸ paused" (when (pos? below) (str " · " below " new below")) " · g resumes")])]]
          (if (empty? rows)
            [[:text {:wrap :none} "   " (span ctx :dim (str "(no " (name (:filter ui)) " events yet)"))]]
            (map #(event-row-view ctx ui % (= (:id sel) (:id %)) w) visible)))))

(defn- events-block [ctx events ui]
  [:tower/wheel-zone {:id :events-wheel}
   [:sized {:grow 1 :build #'events-sized :args [ctx events ui]}]])

;; Detail panel (inline bordered card above footer; stays live as j/k moves selection)

(defn- links-views [ctx links]
  (for [{:keys [label url]} links]
    [:text {:wrap :none}
     (span ctx :info "↗ ")
     (linked ctx url (trunc label 60) {:fg (fg ctx :info)})]))

(defn- agent-link-views [ctx agent]
  (when (:url agent)
    (links-views ctx [{:label (str "t3: " (clean (or (:title agent) (:id agent))))
                       :url   (:url agent)}])))

(defn- command-view [ctx command]
  [:text {:wrap :word}
   (span ctx :info "→ ")
   (span ctx :fg (clean command) {:bold true})])

(defn- needs-detail-body [ctx item]
  (vec (concat [[:text {:wrap :word :style {:fg (fg ctx :dim)}}
                 (str (clean (:rule item))
                      " · since " (or (ago ctx (:since item)) "?")
                      (when (:dismissable? item) " · d dismisses"))]
                (text-with-links ctx (:why item) {:fg (fg ctx :fg)})]
               (when (:command item) [(command-view ctx (:command item))])
               (links-views ctx (:links item)))))

(defn- now-detail-body [ctx ui item]
  (let [d (:data item)]
    (case (:kind item)
      "landing"
      (vec (concat [[:text {:wrap :none :style {:fg (fg ctx :dim)}}
                     (str "landing since " (or (ago ctx (:started d)) "?")
                          (when (next (:members d))
                            (str " · batch of " (count (:members d)) " on " (clean (:branch d)) ": "
                                 (str/join ", " (map (comp clean :id) (:members d))))))]]
                   (links-views ctx (:links d))
                   (agent-link-views ctx (:agent d))))

      "deploy"
      (vec (concat [[:text {:wrap :none :style {:fg (fg ctx :dim)}}
                     (str "run " (clean (:run d))
                          " · machine " (clean (:machine d))
                          " · started " (or (ago ctx (:started d)) "?"))]]
                   (for [line (take-last 6 (:lines d))]
                     [:text {:wrap :word}
                      (span ctx :faint "| ")
                      (span ctx :dim (str (field (:label line) 9) " " (clean (:text line))))])
                   (agent-link-views ctx (:agent d))))

      (vec (concat [[:text {:wrap :none :style {:fg (fg ctx :dim)}}
                     (str (clean (:state d)) " since "
                          (or (clock "HH:mm:ss" ui (human/instant (:since d))) "?"))]]
                   (links-views ctx (:links d))
                   (agent-link-views ctx (:agent d)))))))

(defn- fleet-detail-body [ctx m]
  (let [last   (:last m)
        behind (:behind m)]
    (vec (concat [[:text {:wrap :none :style {:fg (fg ctx :dim)}}
                   (str (clean (:name m)) " · " (clean (:kind m))
                        (when (:host m) (str " on " (clean (:host m)))))]]
                 (if last
                   [[:text {:wrap :word}
                     (span ctx (second (machine-status (dissoc m :hold :deploying? :reboot)))
                           (str (clean (:action last)) " " (clean (:outcome last))))
                     (span ctx :dim (str " " (or (ago ctx (:at last)) "?") " · by "))
                     (agent-span ctx (get-in last [:by :label]) (:agent last))
                     (span ctx :dim (str " · run " (clean (:run last))
                                         (when (:sha last) (str " @ " (subs (:sha last) 0 7)))))]]
                   [[:text {:wrap :none :style {:fg (fg ctx :dim)}} "no deploy recorded"]])
                 (when (:hold m)
                   [[:text {:wrap :none :style {:fg (fg ctx :bad) :bold true}}
                     (str "HELD since " (or (ago ctx (get-in m [:hold :since])) "?")
                          " · run " (clean (get-in m [:hold :run])))]
                    [:text {:wrap :word :style {:fg (fg ctx :bad)}}
                     (clean (or (get-in m [:hold :note]) (get-in m [:hold :reason])))]])
                 (when (get-in m [:reboot :pending?])
                   [[:text {:wrap :word :style {:fg (fg ctx :reboot)}}
                     (str "↻ reboot pending since run " (clean (get-in m [:reboot :since-run]))
                          (case (get-in m [:reboot :source])
                            "boot-time" " · boot time would clear it"
                            "runs"      " · from runs only, so it may be stale"
                            ""))]])
                 [[:text {:wrap :none :style {:fg (fg ctx :dim)}}
                   (cond
                     (nil? behind)      "behind main unknown"
                     (:error behind)    (str "behind main unavailable: " (clean (:error behind)))
                     (:off-main? behind) "deployed off main"
                     (zero? (:n behind)) "on main"
                     (:more? behind)    (str "at least ↓" (:n behind) " landings behind main")
                     :else              (str "↓" (:n behind) " landings behind main"))]]
                 (agent-link-views ctx (:agent last))))))

(defn- event-detail-body [ctx ui e]
  (vec (concat [(text-with-links ctx (str (:subject e) " — " (event-text ctx e)) {:fg (fg ctx :fg)})
                [:text {:wrap :none :style {:fg (fg ctx :dim)}}
                 (str (or (clock "yyyy-MM-dd HH:mm:ss" ui (human/instant (:at e))) "?")
                      " · " (clean (:kind e)) " · " (clean (:level e))
                      (when (:by e) (str " · by " (agent-plain (:by e) (event-agent ctx e)))))]]
               (when (:command e) [(command-view ctx (:command e))])
               (links-views ctx (concat (:links e)
                                        (when (= "land" (:kind e)) (subject-links ctx (:subject e))))))))

(defn- detail-panel [ctx state events ui compact?]
  (when (:detail? ui)
    (let [section (:section ui)
          coll    (get (items state events ui) section)
          [sel]   (selected section coll ui)]
      (when sel
        (let [[panel-title body] (case section
                                   :needs  [(str "Detail: " (clean (:subject sel))) (needs-detail-body ctx sel)]
                                   :now    [(str "Detail: " (clean (or (get-in sel [:data :id])
                                                                       (get-in sel [:data :target]))))
                                            (now-detail-body ctx ui sel)]
                                   :fleet  [(str "Detail: " (clean (:name sel))) (fleet-detail-body ctx sel)]
                                   :events [(str "Detail: " (clean (:subject sel))) (event-detail-body ctx ui sel)])]
          (if compact?
            [:box {:id      :detail-panel
                   :shrink  0
                   :border  {:left :single :fg (fg ctx :info)}
                   :padding {:left 1 :right 1}}
             (into [:vstack {:main-axis-size :min}] body)]
            [:box {:id          :detail-panel
                   :shrink      0
                   :border      {:all :rounded :fg (fg ctx :info)}
                   :title       panel-title
                   :title-align :left
                   :title-fg    (fg ctx :info)
                   :padding     {:left 1 :right 1}}
             (into [:vstack {:main-axis-size :min}] body)]))))))

;; Footer

(defn- footer [ctx state ui w compact?]
  (let [sel-needs (first (selected :needs (needs-items state ui) ui))
        hints     (cond-> ["q quit" "tab section" "j/k select" "enter detail" "esc close"]
                    (and sel-needs (:dismissable? sel-needs)) (conj "d dismiss")
                    (= :events (:section ui)) (conj "f filter" "g tail"))]
    (if compact?
      [:text {:id :footer :height 1 :shrink 0 :wrap :none :style {:fg (fg ctx :dim)}}
       (str " " (str/join " · " hints)
            "   " (name (:section ui))
            (when (:detail? ui) " · detail open"))]
      [:vstack {:id :footer :height 2 :shrink 0}
       (rule ctx w)
       [:text {:wrap :none :style {:fg (fg ctx :dim)}}
        (str " " (str/join " · " hints)
             "   " (name (:section ui))
             (when (:detail? ui) " · detail open"))]])))

;; Root view

(defn- build-root [ctx state events ui now stale-info {:keys [max-width max-height]}]
  (let [w        (max 20 max-width)
        compact? (< max-height 28)]
    (if (nil? state)
      [:vstack {:id :tower-root :grow 1}
       (top-bar ctx ui now stale-info)
       [:box {:grow 1 :padding {:top 1 :left 1}}
        [:text {:id :starting-message :wrap :none :style {:fg (fg ctx :dim)}}
         (if (get-in ui [:link :connected?])
           "starting — waiting for tower's first tick"
           "tower not answering — retrying")]]
       (footer ctx state ui w compact?)]
      [:vstack {:id :tower-root :grow 1}
       (top-bar ctx ui now stale-info)
       [:vstack {:grow 1 :shrink 1}
        (needs-block ctx state ui w)
        (health-bar ctx state ui now w)
        (rule ctx w)
        (now-block ctx state ui w)
        (when-not compact? [:box {:height 1 :shrink 0}])
        (fleet-block ctx state ui w)
        (when-not compact? [:box {:height 1 :shrink 0}])
        (events-block ctx events ui)]
       (detail-panel ctx state events ui compact?)
       (footer ctx state ui w compact?)])))

(defn view
  "Returns the Bramble hiccup for Briar app state `db`."
  [{:keys [state events ui now theme]}]
  (let [now        (or now (Instant/now))
        stale-info (stale state ui now)
        th         (or theme theme/terminal)
        ctx        {:theme         th
                    :pal           (palette th (some? stale-info))
                    :links?        (:links? ui true)
                    :tick          (:tick ui 0)
                    :agents        (:agents state)
                    :subject-links (:submission-links state)
                    :stale?        (some? stale-info)
                    :now           (if (and stale-info (:as-of stale-info)) (:as-of stale-info) now)}]
    [:sized {:grow 1 :build #'build-root :args [ctx state events ui now stale-info]}]))

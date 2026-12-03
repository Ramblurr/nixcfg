(ns nixcfg.tower.view
  "Draws the dashboard. Pure: `(render state events ui now)` returns one fitted line per row and reads
  nothing. `state` and `events` are what the service pushes. `ui` is the client's own part:

  ```
  {:size [120 40] :section :now :sel {:needs <id> :now <id> :fleet <name> :events <id>}
   :detail? false :filter :all :paused? false :looked-at \"<ISO instant>\" :alerted #{<item ids>}
   :pending-dismiss #{} :tick 0 :color? true :links? true :zone nil
   :link {:connected? true :since nil :last-msg nil}
   :stale-after {:serve 35 :runner 30 :sweeps 180}}
  ```

  A nil `state` means tower has not finished its first tick. Selections hold item ids, so a selection
  stays on its item when the lists under it change."
  (:require
   [charm.ansi.sanitize :as san]
   [charm.ansi.width :as width]
   [charm.style.core :as style]
   [clojure.string :as str]
   [nixcfg.deploy.human :as human]
   [nixcfg.tower.derive :as derive])
  (:import
   [java.time Duration Instant ZoneId]
   [java.time.format DateTimeFormatter]))

(def palette
  "The colours of the board, as ANSI 256 numbers. `:reboot` is its own colour, because a switch can no
  longer finish a reboot-pending machine's job."
  {:dim 242 :faint 238 :ok 42 :bad 203 :warn 214 :info 75 :reboot 141 :grey 245})

(def spinner ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])

(def filters
  "The event filters, in the order `f` cycles them."
  [:all :problems :land :deploy])

(defn default-ui
  "Returns a fresh `ui` value."
  []
  {:size            [80 24]
   :section         :now
   :sel             {:needs nil :now nil :fleet nil :events nil}
   :detail?         false
   :filter          :all
   :paused?         false
   :looked-at       nil
   :alerted         #{}
   :pending-dismiss #{}
   :tick            0
   :color?          true
   :links?          true
   :zone            nil
   :link            {:connected? false :since nil :last-msg nil}
   :stale-after     {:serve 35 :runner 30 :sweeps 180}})

(defn clean
  "Returns `text` safe to draw: no escape sequences, no control characters, one line."
  [text]
  (-> (san/strip (str text)) (str/replace #"[\n\t\r]" " ")))

(defn trunc
  "Returns plain `text` cut to `w` cells with an ellipsis. Fields that name things truncate."
  [text w]
  (if (pos? w) (width/truncate (clean text) w :tail "…") ""))

(defn pad
  "Returns plain `text` padded on the right to `w` cells. Counts and times pad."
  [text w]
  (width/pad-right (clean text) w))

(defn field
  "Returns plain `text` cut and padded to exactly `w` cells."
  [text w]
  (pad (trunc text w) w))

(defn- escape-end [s i]
  (let [n (count s)]
    (cond
      (and (< (inc i) n) (= \[ (.charAt s (inc i))))
      (loop [j (+ i 2)] (cond (>= j n) n (<= 64 (int (.charAt s j)) 126) (inc j) :else (recur (inc j))))

      (and (< (inc i) n) (= \] (.charAt s (inc i))))
      (loop [j (+ i 2)]
        (cond (>= j n) n (= \u0007 (.charAt s j)) (inc j)
              (and (= \u001b (.charAt s j)) (< (inc j) n) (= \\ (.charAt s (inc j)))) (+ j 2)
              :else (recur (inc j))))

      :else (min n (+ i 2)))))

(defn fit
  "Returns styled line `s` cut to `w` cells, escapes kept and closed. A line wider than the pane
  wraps and corrupts the renderer's diff, so every rendered line passes through here."
  [s w]
  (let [s (str s)]
    (loop [i 0 out (StringBuilder.) cells 0]
      (cond
        (>= i (count s)) (str out)
        (= \u001b (.charAt s i)) (let [j (escape-end s i)]
                                   (.append out (subs s i j))
                                   (recur j out cells))
        :else (let [ch (subs s i (inc i))
                    cw (width/string-width ch)]
                (if (> (+ cells cw) w)
                  (str out "\u001b[0m\u001b]8;;\u001b\\")
                  (do (.append out ch) (recur (inc i) out (+ cells cw)))))))))

(defn- link [ctx url text]
  (if (and (:links? ctx) url (str/starts-with? url "http"))
    (str "\u001b]8;;" (san/strip-controls url) "\u001b\\" text "\u001b]8;;\u001b\\")
    text))

(defn- paint
  "Returns `text` in `color`, a [[palette]] key, or in the terminal's own colour when `color` is nil.
  Under staleness every colour is grey."
  [ctx color text & {:keys [bold] :or {bold false}}]
  (let [text  (str text)
        color (if (:stale? ctx) :grey color)]
    (cond (not (:color? ctx)) text
          color               (style/styled text :fg (style/ansi256 (palette color)) :bold bold)
          bold                (style/styled text :bold true)
          :else               text)))

(defn- plain-bold [ctx text] (paint ctx nil text :bold true))

(defn- spin [ctx] (if (:stale? ctx) "◌" (nth spinner (mod (:tick ctx) (count spinner)))))

(defn- zone [ui] (if (:zone ui) (ZoneId/of (:zone ui)) (ZoneId/systemDefault)))

(defn- clock [fmt ui instant]
  (when instant (.format (.withZone (DateTimeFormatter/ofPattern fmt) (zone ui)) instant)))

(defn- seconds-between [from to]
  (when (and from to) (max 0 (.getSeconds (Duration/between from to)))))

(defn dur
  "Returns the span from instant `from` to instant `to` as `45s`, `2m05s` or `1h03m`."
  [from to]
  (let [s (seconds-between from to)]
    (when s (cond (>= s 3600) (format "%dh%02dm" (quot s 3600) (quot (rem s 3600) 60))
                  (>= s 60)   (format "%dm%02ds" (quot s 60) (rem s 60))
                  :else       (str s "s")))))

(defn short-age
  "Returns the span from instant `from` to instant `to` as one count and unit: `5s`, `3m`, `2h`, `4d`."
  [from to]
  (let [s (seconds-between from to)]
    (when s (cond (< s 60) (str s "s") (< s 3600) (str (quot s 60) "m")
                  (< s 86400) (str (quot s 3600) "h") :else (str (quot s 86400) "d")))))

(defn- ago [ctx at] (human/age (:now ctx) (human/instant at)))

(def core-sources
  "The sources most of the screen is drawn from. Any of them unavailable makes the screen stale; the
  rest stale only what they feed."
  [:serve :ledger :deploys :runs])

(defn stale
  "Returns why what is on screen is stale, or nil when it is live: `{:what :failed :as-of :age}`
  where `:what` is the words for the bar, `:failed` names the sources down, and `:age` is seconds.
  The whole screen greys under it."
  [state ui ^Instant now]
  (let [after  (:stale-after ui)
        serve  (get-in state [:sources :serve])
        serve-read (human/instant (:read-at serve))
        age    (seconds-between serve-read now)
        failed (vec (filter #(false? (get-in state [:sources % :ok?])) core-sources))
        last-good (first (sort (keep #(human/instant (get-in state [:sources % :read-at])) failed)))]
    (cond
      (and (nil? state) (get-in ui [:link :since]))
      {:what "tower not answering" :failed [] :as-of (human/instant (get-in ui [:link :since]))
       :age  (seconds-between (human/instant (get-in ui [:link :since])) now)}

      (and state (not (get-in ui [:link :connected?])) (get-in ui [:link :since]))
      (let [as-of (or (human/instant (:as-of state)) (human/instant (get-in ui [:link :since])))]
        {:what "tower not answering" :failed [] :as-of as-of :age (seconds-between as-of now)})

      (and state (seq failed))
      {:what   (str (str/join ", " (map name failed)) " unavailable")
       :failed failed :as-of (or last-good serve-read)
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
  (vec (mapcat (fn [h] (cons (dissoc h :guests) (map #(assoc % :host (:name h)) (:guests h)))) (:fleet state))))

(defn- problem? [e] (#{"warn" "fail"} (:level e)))

(def ^:private filter-kinds {:land #{"land" "queue"} :deploy #{"deploy"}})

(defn event-rows
  "Returns the event rows `ui` shows: filtered, consecutive repeats collapsed to `×n`, and the
  since-you-last-looked divider as a row of its own where the mark falls."
  [events ui]
  (let [kept      (case (:filter ui)
                    :problems (filter problem? events)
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
        at        (when looked (first (keep-indexed (fn [i r] (when (.isAfter (human/instant (:at r)) looked) i))
                                                    collapsed)))]
    (if (and at (pos? at))
      (vec (concat (subvec collapsed 0 at) [{:divider true :new (- (count collapsed) at)}]
                   (subvec collapsed at)))
      collapsed)))

(defn items
  "Returns the selectable items of each section: `{:needs :now :fleet :events}`."
  [state events ui]
  {:needs  (needs-items state ui)
   :now    (now-items state)
   :fleet  (fleet-items state)
   :events (vec (remove :divider (event-rows events ui)))})

(def sections
  "The sections, in the order Tab moves through them."
  [:needs :now :fleet :events])

(defn live-sections
  "Returns the sections that hold an item, in Tab order. The fleet and the log always hold a place."
  [state events ui]
  (let [m (items state events ui)]
    (vec (filter #(or (#{:fleet :events} %) (seq (m %))) sections))))

(defn selected
  "Returns the selected item of `section` and its index as `[item index]`, or nil. A missing id
  selects the first item, and for `:events` the newest unless the tail is paused."
  [section coll ui]
  (when (seq coll)
    (let [id   (get-in ui [:sel section])
          id-of (if (= :fleet section) :name :id)
          idx  (or (first (keep-indexed (fn [i x] (when (= id (id-of x)) i)) coll))
                   (if (and (= :events section) (not (:paused? ui))) (dec (count coll)) 0))]
      [(nth coll idx) idx])))

(defn new-alerts
  "Returns the needs-you items of `state` whose id is not in `alerted`."
  [alerted state]
  (vec (remove #(contains? alerted (:id %)) (:needs-you state))))

(defn needs-unknown?
  "Returns whether the sources the needs-you rules read are unavailable, so the items are the last known."
  [state]
  (false? (get-in state [:sources :needs-you :ok?])))

(defn title
  "Returns the terminal title for `state` under `ui` at `now`: readable from across the room."
  [state ui now]
  (let [n          (count (needs-items state ui))
        stale-info (stale state ui now)]
    (cond stale-info            (str "fleet: stale " (or (dur (:as-of stale-info) now) ""))
          (nil? state)          "fleet: starting"
          (pos? n)              (str "fleet: " n (if (= 1 n) " needs you" " need you"))
          (needs-unknown? state) "fleet: needs you unknown"
          :else                 "fleet ok")))

(defn- wrap
  "Returns plain `text` wrapped at `w` cells, whole: a detail shows what its row cuts."
  [text w]
  (let [words (str/split (clean text) #" +")
        lines (loop [[word & more] words lines [] line ""]
                (cond
                  (nil? word) (conj lines line)
                  (> (width/string-width word) w)
                  (let [parts (mapv #(apply str %) (partition-all (max 1 w) word))]
                    (recur more (into lines (cond-> [] (seq line) (conj line)) (butlast parts))
                           (last parts)))
                  (seq line) (if (> (+ (width/string-width line) 1 (width/string-width word)) w)
                               (recur more (conj lines line) word)
                               (recur more lines (str line " " word)))
                  :else (recur more lines word)))]
    lines))

(defn- rule-line [ctx] (paint ctx :faint (apply str (repeat (max 1 (dec (:w ctx))) "━"))))

(defn- header [ctx ui name section & hints]
  (let [hints (remove nil? hints)]
    (str " " (if (= section (:section ui)) (paint ctx :info name :bold true) (plain-bold ctx name))
         (when (seq hints) (paint ctx :faint (str "   " (str/join " · " hints)))))))

(defn- marker [ctx ui section selected?]
  (if selected?
    (paint ctx (if (= section (:section ui)) :warn :dim) "▸" :bold (= section (:section ui)))
    " "))

(defn- agent-text
  "Returns who acts, as `[plain styled]`: an agent by its thread title, linked to the thread, else
  the bare label with a long thread id cut to 8 characters."
  [ctx label agent]
  (cond
    (:title agent) (let [plain (trunc (:title agent) 28)]
                     [plain (link ctx (:url agent) plain)])
    (:id agent)    (let [plain (str "t3 " (subs (:id agent) 0 (min 8 (count (:id agent)))))]
                     [plain (link ctx (:url agent) plain)])
    :else          (let [plain (clean (or label "?"))] [plain plain])))

(defn- event-agent
  "Returns the T3 thread event `e` names in its `:by`, with its title when tower knows it, or nil."
  [ctx e]
  (when-let [id (derive/thread-id (:by e))]
    (or (some #(when (= id (:id %)) %) (:agents ctx)) {:id id})))

(defn- event-text
  "Returns the text of event `e` with the deployer label in it named as [[agent-text]] names it."
  [ctx e]
  (let [agent (event-agent ctx e)]
    (cond-> (str (:text e))
      agent (str/replace (:by e) (first (agent-text ctx (:by e) agent))))))

(defn- by-text [ctx label agent]
  (let [[plain styled] (agent-text ctx label agent)]
    [(str "by " plain) (str (paint ctx :dim "by ") styled)]))

(defn- detail-shell
  "Returns the detail `lines` as `{:detail line}`, those given as `{:command line}` marked `:keep?`: when
  rows are short, [[render]] cuts the other detail lines first."
  [ctx lines]
  (for [line lines]
    (if (map? line)
      {:detail (str "     " (paint ctx :faint "| ") (:command line)) :keep? true}
      {:detail (str "     " (paint ctx :faint "| ") line)})))

(defn- command-lines [ctx command]
  (map-indexed (fn [i line] {:command (str (if (zero? i) (paint ctx :info "→ ") "  ") (clean line))})
               (wrap command (- (:w ctx) 10))))

(defn- links-lines [ctx links]
  (for [{:keys [label url]} links]
    (str (paint ctx :info "↗ ") (link ctx url (paint ctx :info (trunc label 60))))))

(defn- needs-detail [ctx item]
  (detail-shell
   ctx (vec (concat [(paint ctx :dim (str (clean (:rule item)) " · since "
                                           (or (ago ctx (:since item)) "?")
                                           (when (:dismissable? item) " · d dismisses")))]
                    (wrap (:why item) (- (:w ctx) 8))
                    (when (:command item) (command-lines ctx (:command item)))
                    (links-lines ctx (:links item))))))

(defn- needs-block [ctx state ui]
  (let [items    (needs-items state ui)
        unknown? (needs-unknown? state)
        source   (get-in state [:sources :needs-you])
        ctx      (cond-> ctx unknown? (assoc :stale? true))
        why-down (when unknown?
                   (paint ctx :grey (str " · " (clean (:error source)) " · last known "
                                         (or (ago ctx (:read-at source)) "?"))))]
    (cond
      (and (empty? items) unknown?)
      [(str " " (paint ctx :grey "NEEDS YOU unknown" :bold true) why-down)]

      (empty? items)
      [(str " " (paint ctx :dim "ALL CLEAR") (paint ctx :faint " · nothing needs you"))]

      :else
      (vec (concat [(str " " (paint ctx :bad (str "NEEDS YOU (" (count items) ")") :bold true) why-down)]
                   (let [[sel] (selected :needs items ui)]
                     (mapcat (fn [item]
                               (let [on?       (= item sel)
                                     subject-w (min 26 (max 10 (quot (:w ctx) 4)))
                                     age       (or (short-age (human/instant (:since item)) (:now ctx)) "")]
                                 (concat [(str "  " (marker ctx ui :needs on?) " "
                                               (paint ctx :bad "✗ ")
                                               (plain-bold ctx (field (:subject item) subject-w)) " "
                                               (paint ctx nil (trunc (:why item)
                                                                         (max 0 (- (:w ctx) subject-w 10 (count age)))))
                                               (paint ctx :faint (str "  " age)))]
                                         (when (and on? (:detail? ui) (= :needs (:section ui)))
                                           (needs-detail ctx item)))))
                             items)))))))

(defn- health-age [ctx at]
  (if (>= (:w ctx) 95) (ago ctx at) (short-age (human/instant at) (:now ctx))))

(def nixbot-fresh-seconds
  "How old the land queue's probe of nixbot may be before its answer no longer says nixbot's health."
  (* 30 60))

(defn- health-line [ctx state ui now]
  (let [{:keys [queue runner nixbot serve sweep main]} (:health state)
        runner-stale? (source-stale? state ui now :runner)
        part (fn [color text & {:keys [bold] :or {bold false}}] (paint ctx color text :bold bold))
        queue-text (cond (:paused queue)
                         (part :warn (str "queue PAUSED " (clean (get-in queue [:paused :reason])) " "
                                          (or (health-age ctx (get-in queue [:paused :since])) "")) :bold true)
                         (or (:promoting? queue) (:landing state)) "queue running"
                         :else (paint ctx :dim "queue idle"))
        runner-text (cond runner-stale? (paint ctx :grey (str "runner " (clean (:state runner)) " (stale)"))
                          (:held? runner) (part :bad "runner held" :bold true)
                          (= "degraded" (:state runner)) (part :bad "runner degraded" :bold true)
                          :else (paint ctx :dim (str "runner " (clean (or (:state runner) "?")))))
        nixbot-age (some->> (:as-of nixbot) (health-age ctx))
        nixbot-old? (or (nil? nixbot-age) (false? (get-in state [:sources :nixbot :ok?]))
                        (> (seconds-between (human/instant (:as-of nixbot)) (:now ctx)) nixbot-fresh-seconds))
        nixbot-text (cond
                      (nil? nixbot-age)       (paint ctx :grey "nixbot ?")
                      nixbot-old?             (paint ctx :grey (str "nixbot ? " (case (:ok? nixbot) true "ok " false "down " "")
                                                                   nixbot-age))
                      (false? (:ok? nixbot))  (part :bad (str "nixbot DOWN " nixbot-age) :bold true)
                      (true? (:ok? nixbot))   (paint ctx :dim (str "nixbot ok " nixbot-age))
                      :else                   (paint ctx :grey (str "nixbot ? " nixbot-age)))
        serve-text (if (:ok? serve)
                     (paint ctx :dim (str "serve ok" (when (and (:ms serve) (>= (:w ctx) 95))
                                                       (str " " (:ms serve) "ms"))))
                     (part :bad "serve DOWN" :bold true))
        sweep-text (when sweep (str (if (= "succeeded" (:status sweep)) "" (str (paint ctx :bad "✗ ")))
                                    (paint ctx (if (source-stale? state ui now :sweeps) :grey :dim)
                                           (str "sweep " (or (health-age ctx (:at sweep)) "?")
                                                (when (source-stale? state ui now :sweeps) " (stale)")))))
        main-text (when (and (:private main) (>= (:w ctx) 95))
                    (str (paint ctx :dim "main @ ") (paint ctx :info (subs (:private main) 0 7))))
        as-of-text (paint ctx :dim (str "as of " (or (some-> (seconds-between (human/instant (:as-of state)) now)
                                                              (str "s")) "?")
                                       (when (>= (:w ctx) 95) " ago")))
        stale-parts (vec (filter #(and (false? (get-in state [:sources % :ok?]))
                                       (not (contains? (set (concat core-sources [:runner :sweeps])) %)))
                                 [:land-run :logs :main :git :inventory :boots :t3 :connects]))
        stale-text (when (seq stale-parts)
                     (paint ctx :grey (str "stale " (str/join " " (map name stale-parts)))))]
    [(str " " (str/join (paint ctx :faint (if (>= (:w ctx) 95) " · " "·"))
                        (remove nil? [queue-text runner-text nixbot-text serve-text sweep-text
                                      main-text stale-text as-of-text])))]))

(defn- stage-text [ctx {:keys [stage status started finished]} landing]
  (let [build (:build landing)
        name (str stage (when (and (= "nixbot" stage) (:n build)) (str " #" (:n build))))
        name (if (and (= "nixbot" stage) (:url build)) [:linked name (:url build)] [:plain name])]
    (case status
      "ok"      (str (paint ctx :dim (str (second name) " ✓"
                                          (when (> (:w ctx) 110)
                                            (some-> (dur (human/instant started) (human/instant finished))
                                                    (#(str " " %)))))))
      "running" (let [inner (str (second name) " " (spin ctx) " "
                                 (or (dur (human/instant started) (:now ctx)) ""))
                      styled (paint ctx :warn (str "[" inner "]") :bold true)]
                  (if (= :linked (first name)) (link ctx (nth name 2) styled) styled))
      "failed"  (paint ctx :bad (str (second name) " ✗") :bold true)
      "skipped" (paint ctx :faint (str (second name) " –"))
      (paint ctx :faint (second name)))))

(defn- detail-open? [ui section on?] (and on? (:detail? ui) (= section (:section ui))))

(defn- landing-lines [ctx ui item sel]
  (let [l      (:data item)
        [_ by] (by-text ctx (:by l) (:agent l))
        on?    (= item sel)]
    (concat [(str "  " (marker ctx ui :now on?) " " (paint ctx :warn (spin ctx)) " "
                  (let [id (trunc (:id l) 34)]
                    (link ctx (get-in l [:build :url]) (if on? (plain-bold ctx id) id)))
                  "  " by
                  (paint ctx :dim (str " · elapsed " (or (dur (human/instant (:started l)) (:now ctx)) "?")
                                       (when (and (:attempt l) (> (:attempt l) 1))
                                         (str " · attempt " (:attempt l))))))
             (str "      " (str/join (paint ctx :faint " › ") (map #(stage-text ctx % l) (:stages l))))]
            (when (detail-open? ui :now on?)
              (detail-shell ctx (vec (concat [(paint ctx :dim (str "branch " (clean (:branch l))
                                                                    " · run " (clean (:run l))
                                                                    " · landing since "
                                                                    (or (ago ctx (:started l)) "?")))]
                                             (when (get-in l [:build :url])
                                               (links-lines ctx [{:label (str "nixbot build #"
                                                                               (get-in l [:build :n]))
                                                                  :url   (get-in l [:build :url])}]))
                                             (when (get-in l [:agent :url])
                                               (links-lines ctx [{:label (str "t3: " (clean (get-in l [:agent :title])))
                                                                  :url   (get-in l [:agent :url])}])))))))))

(defn- deploy-line [ctx line open?]
  (let [prefix (str "      " (paint ctx :faint "| ") (paint ctx :dim (str (field (:label line) 9) " ")))
        text-w (max 1 (- (:w ctx) 18))]
    (if open?
      (map-indexed (fn [i part] (str (if (zero? i) prefix (str "      " (paint ctx :faint "| ") (pad "" 10)))
                                     (paint ctx :dim part)))
                   (wrap (:text line) text-w))
      [(str prefix (paint ctx :dim (trunc (:text line) text-w)))])))

(defn- deploy-lines [ctx ui item sel]
  (let [d      (:data item)
        [_ by] (by-text ctx (get-in d [:by :label]) (:agent d))
        on?    (= item sel)
        open?  (detail-open? ui :now on?)
        shown  (if open? 6 4)]
    (concat [(str "  " (marker ctx ui :now on?) " " (paint ctx :warn (spin ctx)) " "
                  (field (:target d) 18)
                  (paint ctx :dim (str (clean (:action d)) " · " (clean (or (:reached d) "started")) " · "
                                       (or (dur (human/instant (:started d)) (:now ctx)) "?") " · "))
                  by)]
            (when on?
              (concat (mapcat #(deploy-line ctx % open?) (take-last shown (:lines d)))
                      (when open?
                        (detail-shell ctx (vec (concat [(paint ctx :dim (str "run " (clean (:run d))
                                                                              " · machine " (clean (:machine d))
                                                                              " · started "
                                                                              (or (ago ctx (:started d)) "?")))]
                                                       (when (get-in d [:agent :url])
                                                         (links-lines ctx [{:label (str "t3: " (clean (get-in d [:agent :title])))
                                                                            :url   (get-in d [:agent :url])}])))))))))))

(defn- waiting-lines [ctx ui item sel]
  (let [w      (:data item)
        [_ by] (by-text ctx (:by w) (:agent w))
        on?    (= item sel)]
    (concat [(str "  " (marker ctx ui :now on?) " " (paint ctx :faint "·") " "
                  (paint ctx :dim (str (clean (:state w)) " "))
                  (trunc (:id w) 34) "  " by
                  (paint ctx :faint (str "  " (or (ago ctx (:since w)) ""))))]
            (when (detail-open? ui :now on?)
              (detail-shell ctx (vec (concat [(paint ctx :dim (str "branch " (clean (:branch w))
                                                                    " · " (clean (:state w)) " since "
                                                                    (or (clock "HH:mm:ss" ui (human/instant (:since w))) "?")))]
                                             (when (get-in w [:agent :url])
                                               (links-lines ctx [{:label (str "t3: " (clean (get-in w [:agent :title])))
                                                                  :url   (get-in w [:agent :url])}])))))))))

(defn- now-block [ctx state ui]
  (let [items (now-items state)
        [sel] (selected :now items ui)]
    (vec (concat [(header ctx ui "IN FLIGHT" :now
                          (when (:landing state) "one landing at a time")
                          (when (seq (:waiting state)) (str (count (:waiting state)) " waiting"))
                          (when (seq (:deploys state)) (str (count (:deploys state)) " deploying")))]
                 (when-let [{:keys [reason detail]} (get-in state [:health :queue :paused])]
                   [(str "   " (paint ctx :warn (str "⏸ queue paused: " (trunc reason 24)) :bold true)
                         (when detail (paint ctx :warn (str " · " (trunc detail (max 0 (- (:w ctx) 48)))))))])
                 (when-let [detail (get-in state [:health :runner :detail])]
                   [(str "   " (paint ctx :dim (str "runner " (trunc (get-in state [:health :runner :state]) 12) ": "
                                                (trunc detail (max 0 (- (:w ctx) 30))))))])
                 (if (empty? items)
                   [(str "   " (paint ctx :dim "nothing in flight"))]
                   (mapcat (fn [item] (case (:kind item)
                                        "landing" (landing-lines ctx ui item sel)
                                        "deploy"  (deploy-lines ctx ui item sel)
                                        (waiting-lines ctx ui item sel)))
                           items))))))

(defn- machine-status [m]
  (cond (:hold m)            ["✗" :bad]
        (:deploying? m)      [:spin :warn]
        (get-in m [:reboot :pending?]) ["↻" :reboot]
        (nil? (:last m))     ["·" :faint]
        (= "succeeded" (get-in m [:last :outcome])) ["✓" :ok]
        (#{"failed" "failed-before-activation" "unknown"} (get-in m [:last :outcome])) ["✗" :bad]
        :else                ["?" :warn]))

(defn- machine-suffix [ctx m]
  (let [behind (:behind m)
        parts  (cond-> []
                 (:hold m) (conj "HELD")
                 (and (:last m) (not (:hold m))) (conj (short-age (human/instant (get-in m [:last :at]))
                                                                  (:now ctx)))
                 (and (get-in m [:reboot :pending?]) (or (:hold m) (:deploying? m))) (conj "↻")
                 (:error behind) (conj "↓?")
                 (:off-main? behind) (conj "off main")
                 (and behind (not (:error behind)) (not (:off-main? behind)) (pos? (:n behind 0)))
                 (conj (str "↓" (:n behind) (when (:more? behind) "+"))))]
    (when (seq parts) (str " " (str/join " " parts)))))

(defn- fleet-cell [ctx ui m cell-w selected?]
  (let [[icon color] (machine-status m)
        icon    (if (= :spin icon) (spin ctx) icon)
        suffix  (or (machine-suffix ctx m) "")
        name    (str (when (:host m) "↳") (clean (:name m)))
        name-w  (max 0 (- cell-w 3 (width/string-width suffix)))
        name-styled (if selected? (plain-bold ctx (field name name-w)) (field name name-w))]
    (str (marker ctx ui :fleet selected?) (paint ctx color icon) " " name-styled
         (cond (:hold m) (paint ctx :bad suffix :bold true)
               (get-in m [:reboot :pending?]) (paint ctx :reboot suffix)
               (get-in m [:behind :error]) (paint ctx :grey suffix)
               (pos? (get-in m [:behind :n] 0)) (paint ctx :warn suffix)
               :else (paint ctx :faint suffix)))))

(defn- fleet-detail [ctx ui m]
  (let [last   (:last m)
        [_ by] (when last (by-text ctx (get-in last [:by :label]) (:agent last)))
        behind (:behind m)]
    (detail-shell
     ctx (vec (concat [(paint ctx :dim (str (clean (:name m)) " · " (clean (:kind m))
                                            (when (:host m) (str " on " (clean (:host m))))))]
                      (if last
                        [(str (paint ctx (second (machine-status (dissoc m :hold :deploying? :reboot)))
                                     (str (clean (:action last)) " " (clean (:outcome last))))
                              (paint ctx :dim (str " " (or (ago ctx (:at last)) "?") " · ")) by
                              (paint ctx :dim (str " · run " (clean (:run last))
                                                   (when (:sha last) (str " @ " (subs (:sha last) 0 7))))))]
                        [(paint ctx :dim "no deploy recorded")])
                      (when (:hold m)
                        (cons (paint ctx :bad (str "HELD since " (or (ago ctx (get-in m [:hold :since])) "?")
                                                   " · run " (clean (get-in m [:hold :run])))
                                     :bold true)
                              (map #(paint ctx :bad %)
                                   (wrap (or (get-in m [:hold :note]) (get-in m [:hold :reason])) (- (:w ctx) 8)))))
                      (when (get-in m [:reboot :pending?])
                        [(paint ctx :reboot (str "↻ reboot pending since run "
                                                 (clean (get-in m [:reboot :since-run]))
                                                 (case (get-in m [:reboot :source])
                                                   "boot-time" " · boot time would clear it"
                                                   "runs" " · from runs only, so it may be stale"
                                                   "")))])
                      [(paint ctx :dim (cond (nil? behind) "behind main unknown"
                                             (:error behind) (str "behind main unavailable: "
                                                                   (clean (:error behind)))
                                             (:off-main? behind) "deployed off main"
                                             (zero? (:n behind)) "on main"
                                             (:more? behind) (str "at least ↓" (:n behind)
                                                                  " landings behind main")
                                             :else (str "↓" (:n behind) " landings behind main")))]
                      (when (get-in last [:agent :url])
                        (links-lines ctx [{:label (str "t3: " (clean (get-in last [:agent :title])))
                                           :url   (get-in last [:agent :url])}])))))))

(defn fleet-columns
  "Returns `machines`, in screen order, as at most `cols` columns of the fewest rows that keep each host
  and its guests in one column, so guests sit under their host. Columns are read top to bottom, left to
  right, so the order stays alphabetical."
  [machines cols]
  (let [groups (reduce (fn [gs m] (if (and (:host m) (seq gs)) (conj (pop gs) (conj (peek gs) m)) (conj gs [m])))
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

(defn- fleet-block [ctx state ui]
  (let [machines (fleet-items state)
        [sel]    (selected :fleet machines ui)
        cols     (max 1 (min 4 (quot (dec (:w ctx)) 26)))
        cell-w   (max 18 (quot (- (:w ctx) 2) cols))
        columns  (mapv (fn [column] (mapv #(fleet-cell ctx ui % (dec cell-w) (= % sel)) column))
                       (fleet-columns machines cols))
        blank    (pad "" (dec cell-w))
        rows     (for [r (range (reduce max 0 (map count columns)))]
                   (map #(get % r blank) columns))]
    (vec (concat [(header ctx ui "FLEET" :fleet (str (count machines) " machines, alphabetical")
                          "↳ guest" "✓ age of last deploy" "↓n behind main" "↻ reboot pending")]
                 (for [row rows] (str " " (str/join " " row)))
                 (when (and sel (:detail? ui) (= :fleet (:section ui))) (fleet-detail ctx ui sel))))))

(defn- event-detail [ctx ui e]
  (detail-shell
   ctx (vec (concat (wrap (str (:subject e) " — " (event-text ctx e)) (- (:w ctx) 8))
                    [(paint ctx :dim (str (or (clock "yyyy-MM-dd HH:mm:ss" ui (human/instant (:at e))) "?")
                                          " · " (clean (:kind e)) " · " (clean (:level e))
                                          (when (:by e) (str " · by " (first (agent-text ctx (:by e) (event-agent ctx e)))))))]
                    (when (:command e) (command-lines ctx (:command e)))
                    (links-lines ctx (:links e))))))

(defn- event-line [ctx ui row selected?]
  (if (:divider row)
    (paint ctx :warn (trunc (str "  ━━ since you last looked · " (:new row) " new "
                                 (apply str (repeat 24 "━"))) (:w ctx)))
    (let [subject-w (if (>= (:w ctx) 110) 30 20)
          kind-color (case (:level row) "ok" :ok "fail" :bad "warn" :warn :info)
          text (str (event-text ctx row) (when (> (:n row 1) 1) (str " ×" (:n row))))
          age-text (when (>= (:w ctx) 100) (or (ago ctx (:at row)) ""))
          text-w (max 0 (- (:w ctx) subject-w 20 (if age-text (+ 2 (count age-text)) 0)))]
      (str (if selected? (str (marker ctx ui :events true) " ") "  ")
           (paint ctx :dim (or (clock "HH:mm:ss" ui (human/instant (:at row))) "??:??:??")) "  "
           (paint ctx kind-color (field (:kind row) 6) :bold (#{"fail" "warn"} (:level row))) " "
           (field (:subject row) subject-w) " "
           (case (:level row)
             "fail" (paint ctx :bad (trunc text text-w) :bold true)
             "warn" (paint ctx :warn (trunc text text-w))
             "ok"   (trunc text text-w)
             (paint ctx :dim (trunc text text-w)))
           (when age-text (paint ctx :faint (str "  " age-text)))))))

(defn- events-block
  "Returns the events header, the visible rows and, when open, the selected event's detail. `budget`
  counts only the rows: the newest sits last, like `tail -f`."
  [ctx events ui budget]
  (let [rows  (event-rows events ui)
        plain (vec (remove :divider rows))
        [sel] (selected :events plain ui)
        end   (if (and (:paused? ui) sel)
                (inc (first (keep-indexed (fn [i r] (when (= (:id sel) (:id r)) i)) rows)))
                (count rows))
        start (max 0 (- end (max 0 budget)))
        visible (subvec rows start end)
        below (when (:paused? ui) (count (remove :divider (subvec rows end))))
        detail (when (and sel (:detail? ui) (= :events (:section ui))) (event-detail ctx ui sel))]
    (vec (concat [(header ctx ui "EVENTS" :events (str "filter: " (name (:filter ui)))
                          (when (:paused? ui) (str "⏸ paused" (when (pos? below) (str " · " below " new below")) " · g resumes")))]
                 (when (empty? rows) [(str "   " (paint ctx :dim (str "(no " (name (:filter ui)) " events yet)")))])
                 (map #(event-line ctx ui % (= (:id sel) (:id %))) visible)
                 detail))))

(defn- footer [ctx state ui]
  (let [sel-needs (first (selected :needs (needs-items state ui) ui))
        hints (cond-> ["q quit" "tab section" "j/k select" "enter detail" "esc close"]
                (and sel-needs (:dismissable? sel-needs)) (conj "d dismiss")
                (= :events (:section ui)) (conj "f filter" "g tail"))]
    [(rule-line ctx)
     (paint ctx :dim (trunc (str " " (str/join " · " hints)
                                 "   " (name (:section ui))
                                 (when (:detail? ui) " · detail open"))
                            (:w ctx)))]))

(defn- top-line [ctx state ui now stale-info]
  (if stale-info
    [(paint ctx :warn (trunc (str " STALE — " (:what stale-info) " · data as of "
                                  (or (clock "HH:mm:ss" ui (:as-of stale-info)) "?") " ("
                                  (or (dur (:as-of stale-info) now) "?") " old) · nothing below is live")
                             (:w ctx)) :bold true)]
    (let [left (str " " (plain-bold ctx "TOWER") (paint ctx :faint "  land queue · deploys · fleet · read-only"))
          right (paint ctx :dim (or (clock "HH:mm:ss" ui now) ""))]
      [(str left (apply str (repeat (max 1 (- (:w ctx) (width/string-width left) 9)) " ")) right)])))

(defn- finish
  "Returns `lines` fitted to `w` cells, the last padded out: the renderer leaves the rest of the last
  row as it was."
  [lines w]
  (let [lines (mapv #(fit % w) lines)]
    (if (seq lines) (update lines (dec (count lines)) #(width/pad-right % w)) lines)))

(def ^:private gap {:gap true})

(defn- detail-line? [line] (and (map? line) (contains? line :detail)))

(defn- keep-gaps
  "Returns `lines` with their first `n` gaps as blank lines and the rest dropped."
  [lines n]
  (first (reduce (fn [[out left] line]
                   (cond (not= gap line) [(conj out line) left]
                         (pos? left)     [(conj out "") (dec left)]
                         :else           [out left]))
                 [[] n] lines)))

(defn- trim-details
  "Returns `lines` with at most `room` detail lines: the lines not marked `:keep?` go from the last up."
  [lines room]
  (let [cut (->> (keep-indexed (fn [i line] (when (and (detail-line? line) (not (:keep? line))) i)) lines)
                 reverse
                 (take (max 0 (- (count (filter detail-line? lines)) room)))
                 set)]
    (vec (keep-indexed (fn [i line] (when-not (cut i) line)) lines))))

(defn- scroll
  "Returns at most `h` of `lines`: the first, then the rest scrolled just far enough to end at the
  last detail line."
  [lines h]
  (let [last-detail (last (keep-indexed (fn [i line] (when (detail-line? line) i)) lines))
        end         (max (min h (count lines)) (if last-detail (inc last-detail) 0))]
    (if (<= end h)
      (subvec lines 0 end)
      (into [(first lines)] (subvec lines (- end (dec h)) end)))))

(defn render
  "Returns the lines of the dashboard for `state`, `events`, `ui` and instant `now`: one string per
  row, none wider than the pane. Under staleness every age reads against the stale data's time, so
  frozen data looks frozen."
  [state events ui ^Instant now]
  (let [[w h]      (:size ui)
        stale-info (stale state ui now)
        ctx        {:w (max 20 w) :color? (:color? ui) :links? (:links? ui) :tick (:tick ui 0)
                    :agents (:agents state) :stale? (some? stale-info)
                    :now    (if (and stale-info (:as-of stale-info)) (:as-of stale-info) now)}]
    (if (nil? state)
      (finish (concat (top-line ctx state ui now stale-info)
                    ["" (str " " (paint ctx :dim (if (get-in ui [:link :connected?])
                                                  "starting — waiting for tower's first tick"
                                                  "tower not answering — retrying")))]
                    (repeat (max 0 (- h 5)) "")
                    (footer ctx state ui)) (:w ctx))
      (let [fixed    (vec (concat (top-line ctx state ui now stale-info)
                                  (needs-block ctx state ui)
                                  (health-line ctx state ui now)
                                  [(rule-line ctx)]
                                  (now-block ctx state ui)
                                  [gap]
                                  (fleet-block ctx state ui)
                                  [gap]))
            ftr      (footer ctx state ui)
            avail    (max 1 (- h (count ftr)))
            [sel]    (selected :events (vec (remove :divider (event-rows events ui))) ui)
            ev-open? (boolean (and sel (:detail? ui) (= :events (:section ui))))
            opened   (concat (filter detail-line? fixed) (when ev-open? (event-detail ctx ui sel)))
            plain    (count (remove #(or (detail-line? %) (= gap %)) fixed))
            spare    (- avail plain 1 (if ev-open? 1 0))
            gaps     (max 0 (min (count (filter #{gap} fixed)) (- spare (count opened))))
            room     (- spare gaps)
            shown    (max (count (filter :keep? opened)) (min (count opened) room))
            budget   (max (if ev-open? 1 0) (- avail plain gaps 1 shown))
            body     (-> (keep-gaps fixed gaps)
                         (into (events-block ctx events ui budget))
                         (trim-details room)
                         (scroll avail))
            body     (mapv #(if (detail-line? %) (:detail %) %) body)
            lines    (concat body (repeat (- avail (count body)) "") ftr)]
        (finish lines (:w ctx))))))

(defn render-string
  "Returns [[render]] as one string, as a terminal program draws it."
  [state events ui now]
  (str/join "\n" (render state events ui now)))
(ns nixcfg.deploy.human
  "Draws the output of the `deploy` command for a person at a terminal: status, history and package
  changes as tables, and a deploy as quiet progress lines. It reads the plain format, one label and
  its text on each line, which stays the contract for agents and scripts, and the run records."
  (:require
   [clojure.string :as str])
  (:import
   [java.time Duration Instant LocalDateTime ZoneId ZoneOffset]
   [java.time.format DateTimeFormatter]))

(defn terminal
  "Returns how to draw on an output: `:color?` when it is a terminal (`tty?`) and the environment `env`
  has `NO_COLOR` unset or empty and no `TERM=dumb`; `:unicode?` unless `TERM=dumb`; `:live?`, whether
  a line can be drawn over, when it is a terminal and not `TERM=dumb`. A caller may add `:width`, its
  columns, and `:full?`, to show package changes uncut."
  [tty? env]
  (let [dumb? (= "dumb" (get env "TERM"))]
    {:color?   (boolean (and tty? (not dumb?) (empty? (get env "NO_COLOR"))))
     :unicode? (not dumb?)
     :live?    (boolean (and tty? (not dumb?)))}))

(def ^:private sgr {:bold "1" :dim "2" :red "31" :green "32" :yellow "33" :red-bold "1;31" :green-bold "1;32"
                    :yellow-bold "1;33"})

(defn paint
  "Returns `text` in `style` when `term` has colour, else as it is."
  [term style text]
  (if (and style (:color? term)) (str "\u001b[" (sgr style) "m" text "\u001b[0m") (str text)))

(def ^:private symbols
  {:ok ["✓" "ok"] :fail ["✗" "x"] :active ["●" "*"] :next ["→" "->"] :warn ["!" "!"] :unknown ["?" "?"]
   :pipe ["│" "|"]})

(defn sym
  "Returns the symbol `k` as `term` can show it."
  [term k]
  (get-in symbols [k (if (:unicode? term) 0 1)]))

(defn transient?
  "Returns whether lines labelled `label` only show progress, which a person sees drawn over in place and
  which the plain format leaves out."
  [label]
  (= "copying" label))

(defn strip-ansi
  "Returns `s` without ANSI colour sequences."
  [s]
  (str/replace (str s) #"\u001b\[[0-9;]*m" ""))

(defn parse-line
  "Returns the label and text of `line` of the plain format, or nil and `line` when it has no label."
  [line]
  (let [label (re-find #"^\S+" line)
        n     (count label)
        start (min (count line) (if (<= n 9) 10 (inc n)))]
    (if (and label (< n (count line)) (str/blank? (subs line n start)))
      [label (subs line start)]
      [nil line])))

(defn- header [& names] (mapv #(vector :bold %) names))

(defn- cell-text [c] (if (vector? c) (str (second c)) (str c)))

(defn- clip
  "Returns cell `c` cut to `n` characters, its end an ellipsis when cut."
  [term n c]
  (let [t   (cell-text c)
        ell (if (:unicode? term) "…" "...")]
    (if (<= (count t) n)
      c
      (let [cut (str (subs t 0 (max 0 (- n (count ell)))) ell)]
        (if (vector? c) [(first c) cut] cut)))))

(defn- column-widths [rows]
  (apply mapv (fn [& cells] (apply max (map (comp count cell-text) cells))) rows))

(defn table
  "Returns `rows` as aligned lines, two spaces apart. A cell is a text or `[style text]`. Columns whose
  index is in `right` align right."
  [term rows & {:keys [right indent] :or {right #{} indent ""}}]
  (let [n      (apply max (map count rows))
        rows   (map #(take n (concat % (repeat ""))) rows)
        widths (column-widths rows)]
    (for [row rows]
      (-> (->> row
               (map-indexed (fn [i c]
                              (let [t   (cell-text c)
                                    pad (apply str (repeat (- (widths i) (count t)) \space))
                                    p   (paint term (when (vector? c) (first c)) t)]
                                (if (right i) (str pad p) (str p pad)))))
               (str/join "  ")
               (str indent))
          (str/replace #" +$" "")))))

;; Times

(defn- run-id-instant
  "Returns when run `id` started, from its leading UTC time, or nil."
  [id]
  (when-let [[_ t] (re-find #"^(\d{8}T\d{6})Z" (str id))]
    (.toInstant (LocalDateTime/parse t (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss")) ZoneOffset/UTC)))

(defn instant
  "Returns the instant `s` names, or nil."
  [s]
  (try (Instant/parse (str s)) (catch Exception _ nil)))

(defn age
  "Returns how long before `now` the instant `then` was, as `3m ago`, or nil without `then`."
  [now then]
  (when then
    (let [s (max 0 (.getSeconds (Duration/between then now)))]
      (cond (< s 60)    "just now"
            (< s 3600)  (str (quot s 60) "m ago")
            (< s 86400) (str (quot s 3600) "h ago")
            :else       (str (quot s 86400) "d ago")))))

(defn- seconds-text [ms]
  (let [s (/ ms 1000.0)]
    (if (< s 60) (format "%.1f s" s) (format "%dm %02ds" (long (quot s 60)) (long (mod s 60))))))

(defn- local-time [then]
  (.format (.withZone (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm:ss") (ZoneId/systemDefault)) then))

;; Package changes

(def ^:private size-prefixes "KMGTPEZY")

(defn- size-bytes [text]
  (when-let [[_ n p] (re-matches #"([+-]?[0-9]+(?:\.[0-9]+)?) ([KMGTPEZY])iB" (str text))]
    (* (parse-double n) (Math/pow 1024 (inc (str/index-of size-prefixes p))))))

(defn size-text
  "Returns `bytes` with its sign, in the largest unit that keeps it above 1, as nix does."
  [bytes]
  (loop [v (/ bytes 1024.0) i 0]
    (if (and (<= 1024 (abs v)) (< i (dec (count size-prefixes))))
      (recur (/ v 1024) (inc i))
      (format "%+.1f %siB" v (nth size-prefixes i)))))

(defn parse-change
  "Returns the package, old and new versions and size change of a line of `nix store diff-closures`, or
  nil when `line` is no such line. `:old` or `:new` is nil for a package added or removed."
  [line]
  (when-let [[_ package old new size] (re-matches #"(\S+): (.*) → (.*?)(?:, ([+-]?[0-9.]+ [KMGTPEZY]iB))?"
                                                  (strip-ansi line))]
    {:package package
     :old     (when-not (= "∅" old) old)
     :new     (when-not (= "∅" new) new)
     :bytes   (some-> size size-bytes)}))

(defn- plural [n word] (str n " " word (when (not= 1 n) "s")))

(def ^:private name-max
  "The most characters a package or a version shows, ellipsis included, unless `:full?`."
  25)

(def ^:private name-min
  "The fewest characters a package or a version is cut to, to fit a narrow terminal."
  8)

(defn- fit
  "Returns `rows` of package changes, `[package old arrow new size]`, with the package and versions cut
  to [[name-max]], then the widest of them cut further, to [[name-min]] at most, until the table at
  `indent` fits the `:width` of `term`."
  [term rows indent]
  (let [[pkg old arrow new size] (column-widths rows)
        gaps                     (if (pos? size) 4 3)
        room                     (- (or (:width term) Long/MAX_VALUE) (count indent) arrow size (* 2 gaps))
        [p o n]                  (loop [ws (mapv #(min name-max %) [pkg old new])]
                                   (let [i (apply max-key ws (range (count ws)))]
                                     (if (and (< room (reduce + ws)) (< name-min (ws i)))
                                       (recur (update ws i dec))
                                       ws)))]
    (for [[package from mark to delta] rows]
      [(clip term p package) (clip term o from) mark (clip term n to) delta])))

(defn changes-lines
  "Returns the package changes `lines` of a diff or a deploy as a summary and a table, at `indent`. The
  table cuts long packages and versions ([[fit]]) unless `term` is `:full?`."
  [term lines indent]
  (let [parsed  (map (juxt identity parse-change) lines)
        changes (keep second parsed)
        others  (remove second parsed)
        groups  (group-by #(cond (nil? (:old %)) :added (nil? (:new %)) :removed :else :changed) changes)
        bytes   (keep :bytes changes)
        summary (cond-> []
                  (seq (:changed groups)) (conj (str (plural (count (:changed groups)) "package") " changed"))
                  (seq (:added groups))   (conj (str (count (:added groups)) " added"))
                  (seq (:removed groups)) (conj (str (count (:removed groups)) " removed"))
                  (seq bytes)             (conj (size-text (reduce + bytes))))
        arrow   (sym term :next)
        row     (fn [{:keys [package old new bytes]}]
                  [package (or old [:dim "(added)"]) arrow (or new [:dim "(removed)"])
                   (if bytes (size-text bytes) "")])]
    (concat
     (cond (and (empty? changes) (= ["none"] (map first others))) [(str indent (paint term :dim "no package changes"))]
           (seq changes) [(str indent (if (and (seq (:changed groups)) (empty? (rest summary)))
                                        (first summary)
                                        (str/join ", " (cons (if (seq (:changed groups)) (first summary) (str (plural (count changes) "package") ":"))
                                                             (if (seq (:changed groups)) (rest summary) summary)))))])
     (when (seq changes)
       (let [rows (map row (mapcat groups [:changed :added :removed]))]
         (table term (if (:full? term) rows (fit term rows indent)) :right #{4} :indent indent)))
     (for [[line] others :when (not= "none" line)]
       (str indent (paint term :yellow (str (sym term :warn) " package changes " line)))))))

;; Outcomes

(defn- outcome-cell
  "Returns `outcome` as a table cell: a symbol and the word."
  [term outcome & [action]]
  (let [word (str/join " " (remove nil? [action (some-> outcome (str/replace "-" " "))]))]
    (case outcome
      "succeeded"                           [:green (str (sym term :ok) " " word)]
      ("failed" "failed-before-activation") [:red (str (sym term :fail) " " word)]
      "unknown"                             [:yellow (str (sym term :unknown) " " word)]
      (str "  " word))))

(defn- last-cell
  "Returns the last deploy of a target as a cell: a success only by its symbol and action, anything else
  with its outcome too. Names the target when it is not `machine`."
  [term machine {:keys [target action outcome]}]
  (let [what (str action (when (not= machine target) (str " " target)))]
    (if (= "succeeded" outcome)
      [:green (str (sym term :ok) " " what)]
      (outcome-cell term outcome what))))

(defn- by-text
  "Returns the label of deployer `by`, a T3 thread's id cut to 8 characters."
  [by]
  (str/replace (str by) #"^t3 ([0-9a-f]{8})[0-9a-f-]{20,}$" "t3 $1"))

(defn- commit-text [revision subject?]
  (cond (and (:short revision) subject?) (str (:short revision) " " (:subject revision))
        (:short revision) (:short revision)
        (:sha revision) (subs (:sha revision) 0 (min 8 (count (:sha revision))))
        :else ""))

;; Status

(defn- parse-inflight [text]
  (if-let [[_ id action target by reached since] (re-matches #"(\S+) (\S+) (\S+) by (.*?)(?:, (\S+), since (\S+))?" text)]
    {:id id :action action :target target :by by :reached reached :since since}
    {:text text}))

(defn- parse-hold [text]
  (or (when-let [[_ since run why] (re-matches #"since (\S+) by run (\S+): (.*)" text)]
        {:since since :run run :why why})
      (when-let [[_ run why note] (re-matches #"by run (\S+): (.*) \((not stored yet; .*)\)" text)]
        {:run run :why why :note note})
      {:why text}))

(defn machine-status
  "Returns what the status method's `lines` say of a machine: `:inflight`, `:hold`, the `:last` run of each
  target, `:direct` record counts, and the `:other` lines it cannot read."
  [lines]
  (reduce (fn [s line]
            (let [[label text] (parse-line line)
                  other        #(update s :other conj line)]
              (case label
                "inflight" (if (= "none" text) s (assoc s :inflight (parse-inflight text)))
                "hold"     (if (= "none" text) s (assoc s :hold (parse-hold text)))
                "last"     (if-let [[_ target id action outcome] (re-matches #"(\S+) (\S+) (\S+) (\S+)" text)]
                             (update s :last conj {:target target :id id :action action :outcome outcome})
                             (other))
                "direct"   (if-let [counts (re-matches #"(\d+) not imported, (\d+) unfinished, (\d+) invalid" text)]
                             (assoc s :direct (zipmap [:finished :unfinished :invalid] (map parse-long (rest counts))))
                             (other))
                (other))))
          {:last [] :other []}
          lines))

(defn- unread?
  "Returns whether the status of a machine is incomplete: Swamp could not give it, or a signal cut it short."
  [{:keys [problem cut?]}]
  (boolean (or problem cut?)))

(defn- state-cell [term {:keys [inflight hold] :as s}]
  (cond inflight    [:yellow (str (sym term :active) " busy")]
        hold        [:red (str (sym term :fail) " held")]
        (unread? s) [:red (str (sym term :unknown) " unread")]
        :else       [:dim "idle"]))

(defn- attention
  "Returns the lines under machine `m` of status `s` that need a person: its deploy in flight, its hold,
  direct records, lines it cannot read and what Swamp said went wrong."
  [term now m {:keys [inflight hold direct other problem]} indent]
  (let [next (sym term :next) warn (sym term :warn)]
    (concat
     (when inflight
       [(str indent (if (:id inflight)
                      (str (:action inflight) " " (:target inflight) " by " (:by inflight)
                           (when (:reached inflight) (str ", at " (:reached inflight)))
                           (when-let [t (instant (:since inflight))] (str ", started " (age now t)))
                           (paint term :dim (str " (run " (:id inflight) ")")))
                      (:text inflight)))])
     (when hold
       [(str indent (paint term :red (str "held" (when-let [t (instant (:since hold))] (str " since " (age now t)))
                                          (when (:run hold) (str " by run " (:run hold))) ": " (:why hold)))
             (when (:note hold) (paint term :dim (str " (" (:note hold) ")"))))
        (str indent next " check " m ", then deploy release " m " --reason \"...\"")])
     (when (pos? (:finished direct 0))
       [(str indent (paint term :yellow (str warn " " (plural (:finished direct) "direct run") " not imported"))
             " " next " deploy import")])
     (when (pos? (:unfinished direct 0))
       [(str indent (paint term :yellow (str warn " " (plural (:unfinished direct) "unfinished direct run")))
             " " next " deploy --direct collect " m " once it has ended")])
     (when (pos? (:invalid direct 0))
       [(str indent (paint term :yellow (str warn " " (plural (:invalid direct) "invalid direct record")
                                             "; ignored, left for you to look at")))])
     (for [line other] (str indent line))
     (when problem [(str indent (paint term :red (str "swamp: " problem)))]))))

(defn- newest [runs] (first (sort-by :id #(compare %2 %1) runs)))

(defn- when-of [r] (or (instant (:finishedAt r)) (instant (:startedAt r)) (run-id-instant (:id r))))

(defn- unsettled-lines
  "Returns a line for each last run of machine `m`'s targets but `shown` whose outcome is not a success."
  [term now m runs shown records? indent]
  (for [r (sort-by :target runs)
        :when (and (not= shown r) (not= "succeeded" (:outcome r)))
        :let [[style text] (last-cell term m r)]]
    (str indent (paint term style text)
         (when-let [a (and records? (age now (when-of r)))] (str ", " a))
         (paint term :dim (str " (run " (:id r) ")")))))

(def ^:private no-records "commit and age unavailable")

(defn status-lines
  "Returns the status of `machines`, each `{:machine :lines :runs :problem :cut?}`, as lines: a table with
  one row each, or one machine's detail. `:cut?` is a status a signal cut short. Without `records?`, the
  run records could not be read: no commit and no age."
  [term now machines & {:keys [records?] :or {records? true}}]
  (let [statuses (for [{:keys [machine lines runs problem cut?]} machines]
                   (let [s      (assoc (machine-status lines) :machine machine :problem problem :cut? cut?)
                         by-id  (into {} (map (juxt :id identity)) runs)
                         enrich #(merge % (select-keys (by-id (:id %)) [:revision :startedAt :finishedAt]))]
                     (update s :last #(mapv enrich %))))
        columns  (fn [n row] (if records? row (vec (take n row))))]
    (if (= 1 (count statuses))
      (let [{:keys [machine last] :as s} (first statuses)
            state (state-cell term s)]
        (concat
         [(str (paint term :bold machine) "  " (paint term (first state) (second state)))]
         (attention term now machine s "  ")
         [""]
         (cond (seq last)
               (concat (table term (map #(columns 2 %)
                                        (cons (header "TARGET" "LAST DEPLOY" "AGE" "COMMIT")
                                              (for [r (sort-by :target last)]
                                                [(:target r) (last-cell term (:target r) r) (or (age now (when-of r)) "")
                                                 (commit-text (:revision r) true)]))))
                       (when-not records? [(paint term :dim no-records)]))
               (unread? s) [(paint term :dim "last deploys not read")]
               :else       [(paint term :dim "no deploys recorded")])
         ["" "Run 'deploy history <target>' for earlier runs."]))
      (let [rows    (for [{:keys [machine last] :as s} statuses
                          :let [r (newest last)]]
                      [machine (state-cell term s)
                       (if r (last-cell term machine r) [:dim "-"])
                       (or (some->> r when-of (age now)) "")
                       (commit-text (:revision r) false)])
            lines   (table term (map #(columns 3 %) (cons (header "MACHINE" "STATE" "LAST DEPLOY" "AGE" "COMMIT") rows)))
            busy    (count (filter :inflight statuses))
            held    (count (filter :hold statuses))
            unread  (count (filter unread? statuses))]
        (concat
         [(first lines)]
         (mapcat (fn [line {:keys [machine last] :as s}]
                   (concat [line]
                           (attention term now machine s "  ")
                           (unsettled-lines term now machine last (newest last) records? "  ")))
                 (rest lines) statuses)
         (when-not records? [(paint term :dim no-records)])
         [""
          (str (plural (count statuses) "machine")
               (if (zero? (+ busy held unread))
                 ", all idle"
                 (str ": " (str/join ", " (cond-> []
                                            (pos? busy)   (conj (str busy " busy"))
                                            (pos? held)   (conj (str held " held"))
                                            (pos? unread) (conj (str unread " unread")))))))])))))

;; History

(defn- run-time [r] (or (instant (:startedAt r)) (run-id-instant (:id r))))

(defn history-lines
  "Returns run records `runs`, newest first, as a table."
  [term now runs]
  (concat
   (table term (cons (header "AGE" "TARGET" "ACTION" "RESULT" "COMMIT" "BY" "RUN")
                     (for [r runs]
                       [(or (age now (run-time r)) "") (:target r) (:action r) (outcome-cell term (:outcome r))
                        (commit-text (:revision r) false) (by-text (get-in r [:by :label])) [:dim (:id r)]])))
   ["" "Run 'deploy history <run>' for one run's details."]))

(def reboot-text
  "What a run whose checks found a reboot pending says of it, as the engine says it live."
  "needed for the new kernel")

(def ^:private check-names {"stoppedUnits" "stopped units" "userManagers" "user managers"})

(defn incomplete-text
  "Returns which checks of run record `r` could not be made, by name."
  [r]
  (str "unknown: " (str/join ", " (map #(check-names % %) (get-in r [:checks :incomplete])))))

(defn run-lines
  "Returns run record `r` as a card: its facts, then its package changes."
  [term now r]
  (let [started  (run-time r)
        finished (instant (:finishedAt r))
        took     (when (and started finished) (str " in " (seconds-text (.toMillis (Duration/between started finished)))))
        facts    (cond-> [["target" (str (:target r) (when (= "guest" (:kind r)) (str " (guest on " (:machine r) ")")))]
                          ["action" (:action r)]
                          ["result" (let [[style text] (outcome-cell term (:outcome r))] [style (str text took)])]
                          ["commit" (commit-text (:revision r) true)]
                          ["by" (str (get-in r [:by :label]) (when-let [a (get-in r [:by :actor])] (str " (" a ")")))]
                          ["path" (:path r)]
                          ["started" (if started (str (local-time started) " (" (age now started) ")") "unknown")]]
                   (:rollback r)  (conj ["to" (str (get-in r [:rollback :to]) ", undoing run " (get-in r [:rollback :of]))])
                   (:reason r)    (conj ["reason" (:reason r)])
                   (:error r)     (conj ["error" [:red (:error r)]])
                   (:collected r) (conj ["collected" (str "by " (get-in r [:collected :by]) " at " (get-in r [:collected :at]))])
                   (get-in r [:checks :rebootPending])
                   (conj ["reboot" [:yellow (str (sym term :warn) " " reboot-text)]])
                   (seq (get-in r [:checks :incomplete]))
                   (conj ["checks" [:yellow (str (sym term :warn) " " (incomplete-text r))]]))]
    (concat [(paint term :bold (:id r))]
            (table term facts :indent "  ")
            (when (seq (:changes r)) (cons "" (changes-lines term (:changes r) ""))))))

;; Progress

(def ^:private refusal-details #{"holder" "doing" "revision" "since" "run" "why"})

(defn- verify-line [term text]
  (cond (or (str/starts-with? text "no ") (str/ends-with? text " as expected"))
        (paint term :green (str (sym term :ok) " " text))
        (str/includes? text "unknown")
        (paint term :yellow (str (sym term :warn) " " text))
        :else
        (paint term :red (str (sym term :fail) " " text))))

(defn- timed? [text] (re-matches #"\d+(\.\d+)? s" text))

(defn- result-line [term target text]
  (let [[outcome rest] (str/split text #"(?=[ ,])" 2)
        who (when target (str target " "))]
    (case outcome
      "succeeded" (paint term :green-bold (str (sym term :ok) " " who "succeeded" rest))
      "failed"    (paint term :red-bold (str (sym term :fail) " " who "failed" rest))
      "failed-before-activation" (paint term :red-bold (str (sym term :fail) " " who "failed before activation"
                                                             rest "; nothing was activated"))
      "unknown"   (paint term :yellow-bold (str (sym term :unknown) " " who "result unknown" rest))
      (str "result " text))))

(defn- run-target
  "Returns the target that run `id` names, as a run id does, or nil."
  [id]
  (second (re-matches #"\d{8}T\d{6}Z-(.+)-[0-9a-f]{4}" (str id))))

(defn- verdict-lines
  "Returns the lines that show result `text`, outcome `outcome` of run `id` of `target`, in `state`, and the
  state after. None when that outcome of that run and target shows already."
  [{:keys [term said] :as state} id target outcome text]
  (let [verdict [id target outcome]]
    [(-> state (dissoc :indent) (update :said (fnil conj #{}) verdict))
     (if (contains? said verdict) [] ["" (result-line term target text)])]))

(defn- outcome-lines
  "Returns the lines that show the outcome Swamp stored for run `id` of `target` in `state`, and the state
  after. For an `unknown` outcome, the hold it leaves on the machine and what to do next always show."
  [{:keys [term] :as state} id target outcome]
  (let [[state lines] (verdict-lines state id target outcome outcome)
        m             (or (:machine state) target)]
    [state (cond-> lines
             (= "unknown" outcome)
             (conj (str (sym term :next) " " m " is held: check " m ", then deploy release " m " --reason \"...\"")))]))

(defn- line-for
  "Returns the lines that show `label` and `text` in `state`, and the state after."
  [{:keys [term indent target] :as state} label text]
  (let [said  #(vector state (vec %&))
        plain #(str indent (format "%-9s" label) " " text)
        next  (sym term :next)]
    (cond
      (and (:refusal state) (refusal-details label))
      (said (str "    " (format "%-9s" label) " " text))

      :else
      (let [state (dissoc state :refusal)]
        (case label
          "revision" [state [(str "commit " text)]]
          "build"    [state [(if (timed? text) (paint term :green (str (sym term :ok) " built in " text)) (plain))]]
          "target"   (let [[_ name machine] (re-matches #"(\S+)(?: \((?:host|guest on (\S+))\))?.*" text)]
                       [(-> state (dissoc :run) (assoc :indent "  " :target name :machine (or machine name)))
                        (cond-> [] (:started? state) (conj "") true (conj (paint term :bold text)))])
          "lock"     [state [(str indent (paint term :dim (str "lock " text)))]]
          "run"      (if-let [[_ id run-target outcome] (re-matches #"(\S+) (\S+) (\S+)(?: \(amends unknown\))?" text)]
                       (outcome-lines state id run-target outcome)
                       [(assoc state :run (first (str/split text #" "))) [(str indent (paint term :dim (str "run " text)))]])
          "copying"  (let [line (str indent "copying " text)
                           line (if-let [w (:width term)] (cell-text (clip term (max 1 (dec w)) line)) line)]
                       [(cond-> state (:live? term) (assoc :live (paint term :dim line))) []])
          "copy"     [state [(str indent (if (timed? text) (paint term :green (str (sym term :ok) " copied in " text))
                                             (paint term :dim (str "copy " text))))]]
          "activate" [state [(str indent (if (str/ends-with? text " s")
                                           (paint term :green (str (sym term :ok) " "
                                                                   (if (timed? text) (str "activated in " text) text)))
                                           (paint term :dim (str "activate " text))))]]
          "log"      [state [(str indent (paint term :dim (str "  " (sym term :pipe) " " text)))]]
          "verify"   [state [(str indent (verify-line term text))]]
          "running"  [state [(str indent (paint term :dim (str "running " (str/replace text #"^/nix/store/[a-z0-9]{32}-" ""))))]]
          "reboot"   [state [(str indent (paint term :yellow (str (sym term :warn) " reboot " text)))]]
          "result"   (let [id (:run state)]
                       (verdict-lines state id (or (run-target id) target) (first (str/split text #"[ ,]")) text))
          "error"    [state [(str indent (paint term :red (str "error: " text)))]]
          "next"     [state [(str (if (:refusing state) "" indent) next " " text)]]
          ("busy" "held")
          (if (re-matches #"\S+" text)
            [(assoc state :refusal true :refusing true)
             [(paint term :red-bold (str (sym term :fail) " " text " is " label))]]
            [state [(str indent (paint term (if (str/includes? text "waiting") :yellow :red)
                                       (str (sym term (if (str/includes? text "waiting") :active :fail)) " " label ": " text)))]])
          "refused"  [(assoc state :refusing true) [(paint term :red-bold (str (sym term :fail) " " text))]]
          "cleanup"  [state (if (#{"cleared" "absent"} text) [] [(str indent (paint term :yellow (str (sym term :warn) " cleanup: " text)))])]
          "swamp"    [state [(str indent (paint term :red (str "swamp: " text)))]]
          "warning"  [state [(str indent (paint term :yellow (str "warning: " text)))]]
          "interrupt" [state [(str indent (paint term :yellow (str "interrupt: " text)))]]
          "DIRECT"   [state [(str indent (paint term :yellow (str (sym term :warn) " direct: " text)))]]
          "direct"   (if (re-matches #"\d+ runs? not in Swamp yet" text)
                       [state ["" (str (paint term :yellow (str (sym term :warn) " " text)) " " next " deploy import")]]
                       [state [(str indent (paint term :yellow (str (sym term :warn) " direct: " text)))]])
          "history"  [state [(paint term :dim text)]]
          nil        [state [(str indent text)]]
          [state [(plain)]])))))

(defn printer
  "Returns a new progress printer for `term`, for [[emit]] and [[finish]]."
  [term]
  {:term term :indent "" :changes nil})

(defn finish
  "Returns the lines `state` still holds back, the package changes, and the state without them or its
  live line."
  [{:keys [term indent changes] :as state}]
  [(-> state (assoc :changes nil) (dissoc :live))
   (when changes (concat [""] (changes-lines term changes (or indent "")) [""]))])

(defn emit
  "Returns the lines that show line `label` and `text` of the plain format after `state`, and the state
  after. Holds package changes back until another line or [[finish]], to show them as one table."
  [state label text]
  (if (= "changes" label)
    [(-> state (update :changes (fnil conj []) text) (dissoc :live)) []]
    (let [[state held]  (finish state)
          [state lines] (line-for state label text)
          held          (if (and (seq held) (= "" (first lines))) (butlast held) held)]
      [(assoc state :started? true) (concat held lines)])))

(defn screen
  "Returns what to write to turn the screen of printer state `before` into that of `after`, which [[emit]]
  or [[finish]] returned with `lines`: blank out the live line of `before`, print `lines`, then draw the
  live line of `after`, a transient line, without a newline. It moves only with a carriage return."
  [before after lines]
  (let [old (:live before)]
    (str (when old (str "\r" (apply str (repeat (count (strip-ansi old)) \space)) "\r"))
         (apply str (map #(str % "\n") lines))
         (:live after))))

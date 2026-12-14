(ns t3-dots-bridge.runs
  "The Activity screen's runs: the main thread's runs with their titles, summaries and token counts,
  each run's steps grouped as MAIN and per subagent, and live step updates for the sheets the apps
  have open.

  The activity records [[t3-dots-bridge.t3]] reads from T3 land in the store. A subagent's steps
  are the turn items of its child thread: the bridge follows a running child while some app watches
  its run, reads an ended delegated task's child once for its token counts, and reads any child a
  sheet shows that it has not read. A delegated task and its follow-ups share one child thread; each
  has the steps and tokens of the child runs that work on it. Reads that wait for T3 run on the
  reader, a thread of their own, or on the thread that answers a sheet, never on the thread that
  takes T3's events.

  A context `ctx` holds `:store`, `:t3`, `:thread` (the main thread), `:titles` (the title worker),
  `:titles-config`, `:title-dir`, `:reader` (see [[reader]]), `:read-timeout-ms` (how long a sheet
  waits for a child thread), `:watching` (an atom of app channel to watched run id), `:children` (an
  atom of the child threads followed live), `:touched` (an atom of the runs imported since the last
  [[flush-titles!]]), `:broadcast!` (send a frame to every app), `:send!` (send a frame to one app),
  `:on-child-events` (handle a followed child's events) and `:log`."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [t3-dots-bridge.store :as store]
            [t3-dots-bridge.t3 :as t3]
            [t3-dots-bridge.titles :as titles])
  (:import [java.util Base64]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def runs-page-size 30)
(def steps-page-size 40)
(def max-subagent-groups 8)
(def max-detail 240)
(def max-result 4000)
(def max-frame-bytes (* 64 1024))
(def title-window-ms
  "How far back the model titles runs, and the bridge reads history: runs of the last 30 days."
  (* 30 24 3600 1000))
(def max-history-runs
  "The most runs the bridge keeps from a snapshot of the main thread, its history from T3."
  500)
(def ^:private history-retry-ms 60000)
(def read-retry-ms
  "How long the bridge waits before it reads a delegated task's child thread again after a failed
  read; it doubles the wait for each failure, up to [[max-read-retries]] tries."
  5000)
(def ^:private max-read-retries 6)

(def ^:private ended-states #{"completed" "failed" "stopped"})

(defn- cut [s n]
  (when s
    (let [s (str/trim (str s))]
      (if (<= (count s) n) s (str (str/trim (subs s 0 (dec n))) "…")))))

(defn frame-bytes
  "Return the size of `frame` as JSON, in bytes."
  [frame]
  (alength (.getBytes ^String (json/generate-string frame) "UTF-8")))

;; Cursors are opaque to the app: base64url of JSON.

(defn encode-cursor
  "Return the cursor of value `v`, which [[decode-cursor]] reads back."
  [v]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) (.getBytes ^String (json/generate-string v) "UTF-8")))

(defn decode-cursor
  "Return the value of cursor `s`, or throw ex-info with `:code \"bad_cursor\"`."
  [s]
  (try (json/parse-string (String. (.decode (Base64/getUrlDecoder) (str s)) "UTF-8"))
       (catch Exception _ (throw (ex-info "bad cursor" {:code "bad_cursor"})))))

;; The reader

(defn reader
  "Start the reader: the thread that reads from T3 for the run list, one job at a time, so that no
  read holds up T3's events or the phone. Stop it with [[stop-reader!]]."
  [log]
  (let [queue (LinkedBlockingQueue.)
        pending (atom #{})
        running (atom true)]
    {:queue queue :pending pending :running running :retries (atom {})
     :thread (future
               (while @running
                 (when-let [[k job] (.poll queue 250 TimeUnit/MILLISECONDS)]
                   (try (job)
                        (catch Exception e (log "Reading" (pr-str k) "from T3 failed:" (ex-message e)))
                        (finally (swap! pending disj k))))))}))

(defn stop-reader!
  "Stop the reader once its current job ends."
  [{:keys [running thread]}]
  (reset! running false)
  (deref thread 5000 nil))

(defn- later!
  "Run `job` on the reader, unless a job under key `k` waits or runs there already."
  [{{:keys [queue pending]} :reader} k job]
  (let [[old] (swap-vals! pending conj k)]
    (when-not (contains? old k)
      (.put ^LinkedBlockingQueue queue [k job]))))

;; Token counts

(defn- shown-tokens
  "Return token counts `usage` as the app shows them, T3's way: new input, output, cache reads and the
  cache hit rate."
  [{:keys [input output cached partial?]}]
  (let [all-input (+ input cached)]
    {:in input :out output :cached cached
     :cache_hit (when (pos? all-input) (double (/ (Math/round (* 1000.0 (/ cached all-input))) 1000)))
     :partial partial?}))

(defn- tokens
  "Return token counts `usage` as [[shown-tokens]] does, or nil when there were no counted turns."
  [{:keys [turns] :as usage}]
  (when (pos? turns) (shown-tokens usage)))

(defn- delegated? [{:keys [origin child-thread]}]
  (and (= "delegated" origin) (some? child-thread)))

(defn- tokens-in?
  "Whether the store has every token count of `subagent`: a delegated task's once the bridge read its
  child thread after it ended. T3 counts a native subagent's tokens with its parent's, and a
  workflow's in its record."
  [{:keys [read?] :as subagent}]
  (or (not (delegated? subagent)) (true? read?)))

(defn- scope
  "Return the scope, as [[store/steps-page]] takes it, of the steps and token counts of `subagent`:
  for a delegated task, the runs of its child thread that work on it, else its whole child thread.
  Nil when it has no child thread."
  [store {:keys [id child-thread] :as subagent}]
  (when child-thread
    (if (delegated? subagent)
      [:task child-thread id (= id (:id (first (store/subagents-in store child-thread))))]
      [:thread child-thread])))

(defn- delegate-usage
  "Return the summed token counts of delegated task `subagent`'s runs, partial until the bridge has
  read its thread after it ended."
  [store subagent]
  (cond-> (store/usage-sum store (scope store subagent))
    (not (tokens-in? subagent)) (assoc :partial? true)))

(defn- subagent-tokens
  "Return the token counts of `subagent`: its runs' for a delegated task, its workflow's total for a
  workflow, else nil."
  [store {:keys [workflow-tokens] :as subagent}]
  (cond
    workflow-tokens {:total workflow-tokens}
    (delegated? subagent) (tokens (delegate-usage store subagent))))

(defn summary
  "Return the summary the app shows of stored run `run`."
  [store {:keys [id title summary status origin requested-at started-at ended-at message-id] :as run}]
  (let [{:keys [steps failed]} (store/step-counts store (:thread run) id)
        subagents (store/subagents-of store id)
        sub-tokens (keep #(subagent-tokens store %) subagents)
        sub-total (reduce + 0 (keep (fn [{:keys [in out total]}] (or total (when in (+ in out)))) sub-tokens))]
    {:id id
     :title (or title (:title (titles/fallback run)))
     :summary summary
     :status status
     :origin (or origin "you")
     :started_at (or started-at requested-at)
     :ended_at ended-at
     :steps steps
     :failed_steps failed
     :subagents (count subagents)
     :tokens (some-> (tokens (store/usage-sum store [:run id]))
                     (cond-> (pos? sub-total) (assoc :subagents sub-total)
                             (or (not-every? tokens-in? subagents) (some :partial sub-tokens)) (assoc :partial true)))
     :message_id (let [event (some->> message-id (str "msg:") (store/kv store))]
                   (when (and event (not= "none" event)) event))}))

(defn- run-update! [{:keys [store broadcast!]} run]
  (broadcast! {:type "run_update" :run (summary store run)}))

;; Records in

(defn- import-run! [{:keys [store thread touched] :as ctx} {:keys [id] :as record}]
  (let [old (store/run store id)
        run (merge old (dissoc record :kind :task) {:thread thread})]
    (when (not= old run)
      (store/put-run! store run)
      (swap! touched conj id)
      (when (not= (:status old) (:status run))
        (run-update! ctx run)))))

(defn- import-text!
  "Keep the text of the user message that starts a run as its prompt, with who sent it, and the
  newest agent text as its answer. Once the bridge has the run, only the message T3 names as its
  start is its prompt, never a later steer; before, the first message that comes starts it."
  [{:keys [store thread touched]} {:keys [run message-id role text at origin]}]
  (let [old (store/run store run)
        new (if (= :user role)
              (if (if (:message-id old)
                    (= message-id (:message-id old))
                    (or (nil? (:prompt-id old)) (= message-id (:prompt-id old))))
                (assoc old :prompt text :prompt-id message-id :origin origin)
                old)
              (if (>= (or at 0) (or (:answer-at old) 0))
                (assoc old :answer text :answer-at at)
                old))]
    (when (not= old new)
      (store/put-run! store (merge {:id run :thread thread :ordinal 0 :status "queued"} new))
      (swap! touched conj run))))

(defn- group-header
  "Return the header of the group of `subagent`, the `n`th of its run: everything but its steps."
  [store {:keys [id title model status] :as subagent} n]
  {:key id :label (format "SUBAGENT %02d" n) :title (cut title 120) :model model :status status
   :tokens (subagent-tokens store subagent)})

(defn- watchers
  "Return the app channels that watch run `run-id`."
  [{:keys [watching]} run-id]
  (keep (fn [[ch run]] (when (= run run-id) ch)) @watching))

(defn- push-steps!
  "Send the apps that watch `run-id` the group whose header `(header)` returns, with `steps`."
  [{:keys [send!] :as ctx} run-id header steps]
  (when-let [chs (seq (watchers ctx run-id))]
    (let [header (header)]
      (doseq [ch chs]
        (send! ch {:type "run_steps" :run run-id :group (:key header) :header header :steps steps})))))

(defn- main-header [run]
  {:key "main" :label "MAIN" :title nil :model (:model run) :status (:status run)})

(defn- subagent-number [store {:keys [id run]}]
  (inc (.indexOf ^java.util.List (mapv :id (store/subagents-of store run)) id)))

(defn- subagent-of-step
  "Return the subagent a step of child run `run` in child thread `thread` belongs to: the delegated
  task the run works on, else the thread's original task or native subagent."
  [store thread run]
  (or (some->> (not-empty run) (store/child-run-task store) (store/subagent store))
      (first (store/subagents-in store thread))))

(defn- clean-step [step]
  (-> step (dissoc ::store/key) (update :title cut 120) (update :detail cut max-detail)))

(defn- import-step!
  "Store `step` of thread `thread`: in the main thread a step of its run, in a child thread a step of
  its subagent, whose thread may have no runs."
  [{:keys [store] :as ctx} thread {:keys [run ordinal updated step]} main-thread]
  (let [step (clean-step step)
        at (or (:at step) 0)]
    (if (= thread main-thread)
      (when (and run (store/put-step! store thread run at ordinal updated step))
        (push-steps! ctx run #(main-header (store/run store run)) [step]))
      (when (store/put-step! store thread (or run "") at ordinal updated step)
        (when-let [sa (subagent-of-step store thread run)]
          (push-steps! ctx (:run sa) #(group-header store sa (subagent-number store sa)) [step]))))))

(declare sync-follows! read-later!)

(defn- import-subagent!
  "Store subagent `record`, unless the store has it from a later update."
  [{:keys [store] :as ctx} {:keys [id] :as record}]
  (let [old (store/subagent store id)
        new (assoc (dissoc record :kind) :read? (boolean (and (:read? old) (= (:status old) (:status record)))))]
    (when (and (not= old new) (<= (or (:updated old) 0) (:updated new)))
      (store/put-subagent! store new)
      (push-steps! ctx (:run new) #(group-header store new (subagent-number store new)) [])
      (when (and (ended-states (:status new)) (not (tokens-in? new)))
        (store/after-commit! store #(read-later! ctx id)))
      (sync-follows! ctx))))

(defn import!
  "Store activity record `record` of thread `from`, and tell the apps what changed. Only the main
  thread's runs are kept; a child thread gives the task each of its runs works on, steps and token
  counts. Call [[flush-titles!]] after a batch."
  [{:keys [store thread] :as ctx} from {:keys [kind] :as record}]
  (let [main? (= from thread)]
    (case kind
      :run (if main? (import-run! ctx record) (store/put-child-run! store from (:id record) (:task record)))
      :run-text (when main? (import-text! ctx record))
      :step (import-step! ctx from record thread)
      :subagent (when main? (import-subagent! ctx record))
      :usage (store/put-turn-usage! store (assoc record :thread from))
      nil)))

;; Following running children

(defn- live-children
  "Return the child threads that should be followed now: those of running subagents of watched runs."
  [{:keys [store watching]}]
  (set (for [run (set (vals @watching))
             {:keys [child-thread status]} (store/subagents-of store run)
             :when (and child-thread (= "running" status))]
         child-thread)))

(defn sync-follows!
  "Follow the child threads the watched runs need live, and stop following the others."
  [{:keys [t3 children on-child-events] :as ctx}]
  (let [wanted (live-children ctx)
        [followed] (reset-vals! children wanted)]
    (doseq [child wanted :when (not (followed child))]
      (t3/follow! t3 child (fn [events _] (on-child-events child events))))
    (doseq [child followed :when (not (wanted child))]
      (t3/unfollow! t3 child))))

(defn watch!
  "Watch run `run-id` for app channel `ch`, or stop watching when nil."
  [{:keys [watching] :as ctx} ch run-id]
  (if run-id (swap! watching assoc ch run-id) (swap! watching dissoc ch))
  (sync-follows! ctx))

;; Reading child threads

(defn- read-child!
  "Read the child thread of subagent `subagent` from T3 within `timeout-ms` and store its records.
  Once the read covers the subagent's end, mark it read. Return nil, or why the read failed."
  [{:keys [store t3 log] :as ctx} {:keys [id child-thread status]} timeout-ms]
  (try
    (let [records (t3/thread-records t3 child-thread timeout-ms)]
      (store/transaction store
                         #(do (doseq [r records] (import! ctx child-thread r))
                              (let [stored (store/subagent store id)]
                                (when (and (ended-states status) (= status (:status stored)))
                                  (store/put-subagent! store (assoc stored :read? true))))))
      nil)
    (catch Exception e
      (log "Reading" child-thread "failed:" (ex-message e))
      (cut (str "T3 did not send this subagent's steps: " (ex-message e)) max-detail))))

(defn- read-later!
  "Read on the reader the child thread of ended delegated task `id` for its token counts, and tell
  the apps its run's new totals. A task has one read at most, queued, running or waiting to be tried
  again: a call while one is queued or runs does nothing, and a call while one waits tries it now,
  as [[synchronized!]] does once T3 is back. A failed read is tried again after [[read-retry-ms]],
  then twice as long, up to [[max-read-retries]] tries; `retry` is the wait that tries it, which a
  sooner try replaces."
  ([ctx id] (read-later! ctx id nil))
  ([{:keys [store] {:keys [retries running]} :reader :as ctx} id retry]
   (later! ctx [:task id]
           #(let [current? (fn [waiting] (or (nil? retry) (identical? retry waiting)))
                  [old] (swap-vals! retries (fn [m] (cond-> m (current? (m id)) (dissoc id))))
                  failures (get-in old [id :failures] 0)
                  sa (store/subagent store id)]
              (when (and (current? (old id)) sa (ended-states (:status sa)) (not (tokens-in? sa)))
                (if (nil? (read-child! ctx sa t3/request-timeout-ms))
                  (some->> (store/run store (:run sa)) (run-update! ctx))
                  (when (< (inc failures) max-read-retries)
                    (let [retry {:failures (inc failures)}]
                      (swap! retries assoc id retry)
                      (future (Thread/sleep (* read-retry-ms (bit-shift-left 1 failures)))
                              (when @running (read-later! ctx id retry)))))))))))

(defn- read-children!
  "Read in parallel each child thread of `subagents` not read yet, each within the sheet's wait.
  Return a map of subagent id to why its read failed."
  [{:keys [read-timeout-ms] :as ctx} subagents]
  (let [reads (doall (for [{:keys [id child-thread read?] :as sa} subagents
                           :when (and child-thread (not read?))]
                       [id (future (read-child! ctx sa read-timeout-ms))]))]
    (into {} (keep (fn [[id error]] (some->> @error (vector id)))) reads)))

;; Titles

(defn- titleable?
  "Whether the model may title run `run` at `now`: it ended within [[title-window-ms]] and its message
  is in, the one T3 names as its start now, and, when it completed, the agent's answer too."
  [{:keys [status ended-at prompt prompt-id message-id answer]} now]
  (boolean (and (ended-states status) ended-at (> ended-at (- now title-window-ms))
                (not (str/blank? prompt)) (= prompt-id message-id)
                (or (not (str/blank? answer)) (not= "completed" status)))))

(defn flush-titles!
  "Hand the title worker the runs imported since the last call that have no title and are ready
  for one, see [[titleable?]]. Call after each batch of records, so the model reads a run whole."
  [{:keys [store titles touched]} now]
  (let [[ids] (reset-vals! touched #{})]
    (when titles
      (doseq [id ids
              :let [{:keys [ordinal titled] :as run} (store/run store id)]
              :when (and run (nil? titled) (titleable? run now))]
        (titles/title! titles id ordinal)))))

(defn title-job
  "Return the title worker's job: title the run it is handed with the model, or, when that fails,
  with [[titles/fallback]], and tell the apps. A model answer without a summary keeps the model's
  title with the fallback's summary, and the model is asked again on the next start."
  [{:keys [store titles-config title-dir log] :as ctx}]
  (fn [id]
    (when-let [run (store/run store id)]
      (when (and (not= "model" (:titled run)) (titleable? run (System/currentTimeMillis)))
        (let [[steps] (store/steps-page store [:run id] nil steps-page-size)
              fallback (titles/fallback run)
              {:keys [title summary titled]}
              (try (let [{:keys [title summary]} (titles/generate titles-config title-dir run (map :title steps))]
                     (if summary
                       {:title title :summary summary :titled "model"}
                       {:title title :summary (:summary fallback) :titled "fallback"}))
                   (catch Exception e
                     (log "The model gave run" id "no title:" (ex-message e))
                     (assoc fallback :titled "fallback")))
              now (store/run store id)]
          ;; The record may have changed while the model wrote, even to start from another message.
          (when (= (:prompt-id run) (:prompt-id now) (:message-id now))
            (let [new (assoc now :title title :summary summary :titled titled)]
              (store/put-run! store new)
              (run-update! ctx new))))))))

;; History

(defn- covered-key
  "The key of when the bridge's history of `thread` starts, in ms since the epoch: it holds every run
  of the thread since. Missing until the bridge has read the thread's history."
  [thread]
  (str "covered:" thread))

(defn- run-at [{:keys [started-at requested-at]}] (or started-at requested-at))

(defn- import-runs!
  "Store the runs among activity records `records` of the main thread of the last [[title-window-ms]]
  before `now`, at most [[max-history-runs]], newest first, each with its texts, steps, subagents and
  token counts in one transaction. With `fill?`, a run the store has keeps its record and is only
  filled in. Return when the runs stored start: the oldest stored run's start when the limit left
  runs out, else the window's."
  [{:keys [store thread] :as ctx} records now fill?]
  (let [by-run (group-by :run (remove #(= :run (:kind %)) records))
        ;; A message T3 moved to another run, as a queued message it made a steer, still starts its own.
        prompts (into {} (keep #(when (= :user (:role %)) [(:message-id %) %])) records)
        recent (->> records
                    (filter #(and (= :run (:kind %))
                                  (> (or (:ended-at %) (:requested-at %) 0) (- now title-window-ms))))
                    (sort-by :ordinal >))
        kept (take max-history-runs recent)]
    (doseq [{:keys [id message-id] :as run} kept]
      (store/transaction store
                         #(doseq [record (cond->> (distinct (concat (by-run id) (some-> (prompts message-id) (assoc :run id) list)))
                                           (not (and fill? (store/run store id))) (cons run))]
                            (import! ctx thread record))))
    (if (> (count recent) max-history-runs)
      (or (run-at (last kept)) now)
      (- now title-window-ms))))

(defn- covered!
  "Keep that the store holds every run of the main thread since `since`, in ms since the epoch, as
  well as since any earlier start it held before."
  [{:keys [store thread]} since]
  (let [k (covered-key thread)]
    (store/transaction store #(store/kv-put! store k (min since (store/kv store k since))))))

(defn import-snapshot!
  "Store T3's snapshot of the main thread, activity records `records`, as [[import-runs!]] does, and
  tell the apps what changed. Call it in order with the thread's other events. A `whole?` snapshot
  holds the thread's history, so the bridge reads it from T3 no more."
  [ctx records whole? now]
  (let [since (import-runs! ctx records now false)]
    (when whole? (covered! ctx since))))

(defn- read-history!
  "Read the main thread from T3 and store its runs, as [[import-runs!]] does, and return when they
  start. T3's history pages hold turn items only, so the bridge reads its whole snapshot, the
  thread's runs and token counts with them. The read runs beside the live events, so a run the store
  has keeps its record, which those events keep current; its texts, steps, subagents and token counts
  are filled in, since T3's window can carry a run without them. The apps are not told: they read the
  runs when they show them."
  [{:keys [t3 thread] :as ctx} now]
  (import-runs! (assoc ctx :broadcast! (fn [_])) (t3/thread-records t3 thread t3/request-timeout-ms) now true))

(defn- history-later!
  "Read the main thread's history on the reader once, see [[read-history!]], then title its runs and
  count its delegated tasks. A failed read is tried again after a minute."
  [{:keys [store thread reader log] :as ctx}]
  (let [k (covered-key thread)]
    (when-not (store/kv store k)
      (later! ctx [:history]
              #(let [now (System/currentTimeMillis)]
                 (try
                   (when-not (store/kv store k)
                     (covered! ctx (read-history! ctx now)))
                   (flush-titles! ctx now)
                   (doseq [{:keys [id]} (store/unread-delegates store (- now title-window-ms))]
                     (read-later! ctx id))
                   (catch Exception e
                     (log "Reading the history of" thread "failed:" (ex-message e) "; trying again in a minute")
                     (future (Thread/sleep history-retry-ms)
                             (when @(:running reader) (history-later! ctx))))))))))

(defn catch-up!
  "On start: hand the title worker every run of the main thread that ended within
  [[title-window-ms]], is ready for a title and has none from the model, such as one whose call
  failed."
  [{:keys [store thread titles]} now]
  (doseq [{:keys [id ordinal] :as run} (store/untitled-runs store thread (- now title-window-ms))
          :when (titleable? run now)]
    (titles/title! titles id ordinal)))

(defn synchronized!
  "Once the bridge has caught up with the main thread, after each connect to T3: read the delegated
  tasks that ended unread, such as those whose read T3 dropped while it was away, and read the
  thread's history once, unless T3's whole snapshot of it came."
  [{:keys [store] :as ctx} now]
  (doseq [{:keys [id]} (store/unread-delegates store (- now title-window-ms))]
    (read-later! ctx id))
  (history-later! ctx))

;; Pages

(defn fit
  "Return the first of the frames `(make x)` makes for each `x` of `xs` that fits in
  [[max-frame-bytes]], else the last."
  [make xs]
  (or (some #(let [frame (make %)] (when (<= (frame-bytes frame) max-frame-bytes) frame)) xs)
      (make (last xs))))

(defn runs-page
  "Return the `runs` reply: up to `limit` runs of the main thread before cursor `before`, newest first."
  [{:keys [store thread]} before limit]
  (let [before (some-> before decode-cursor long)
        limit (max 1 (min runs-page-size (or limit runs-page-size)))]
    (fit (fn [n]
           (let [rows (store/runs-page store thread before (inc n))
                 page (take n rows)]
             {:type "runs" :runs (mapv #(summary store %) page)
              :before (when (> (count rows) n) (encode-cursor (:ordinal (last page))))}))
         (range limit 0 -1))))

(defn- group
  "Return the group with `header` of the steps of `scope`: the newest `n` before cursor `before`,
  oldest first, and the cursor of the earlier ones, or nil. No steps without a scope."
  [store header scope before n]
  (if-not scope
    (assoc header :steps [] :earlier nil)
    (let [[steps more?] (store/steps-page store scope before n)]
      (assoc header
             :steps (mapv clean-step steps)
             :earlier (when (and more? (seq steps)) (encode-cursor (::store/key (first steps))))))))

(defn- groups
  "Return the headers of run `run`'s groups, each with the scope of its steps: `[header scope]`. A
  subagent whose child thread could not be read has the reason in `errors`, by subagent id."
  [store run subagents errors]
  (into [[(main-header run) [:run (:id run)]]]
        (map-indexed (fn [i {:keys [id] :as sa}]
                       [(cond-> (group-header store sa (inc i)) (errors id) (assoc :error (errors id)))
                        (scope store sa)]))
        subagents))

(defn- halves
  "Return `n`, its half, its quarter and so on down to 1, then 0."
  [n]
  (concat (take-while pos? (iterate #(quot % 2) n)) [0]))

(defn run-reply
  "Return the `run` reply for run `run-id`: its summary, its result and its groups, MAIN and the
  first [[max-subagent-groups]] subagents, each with its newest steps, then the headers of the
  other subagents as fit. With `group-key`, only that group, before cursor `before`. Read the child
  threads the reply shows that were not read yet, each within the sheet's wait. Nil for a run the
  bridge does not have."
  [{:keys [store] :as ctx} run-id group-key before]
  (when (store/run store run-id)
    (let [before (some-> before decode-cursor)
          subagents (store/subagents-of store run-id)
          errors (read-children! ctx (if group-key
                                       (filter #(= group-key (:id %)) subagents)
                                       (take max-subagent-groups subagents)))
          run (store/run store run-id)
          all (groups store run (store/subagents-of store run-id) errors)
          picked (if group-key
                   (filter #(= group-key (:key (first %))) all)
                   (take (inc max-subagent-groups) all))
          more (when-not group-key (mapv first (drop (count picked) all)))
          base (cond-> {:type "run" :run (summary store run) :result (cut (:answer run) max-result)}
                 group-key (assoc :group group-key))
          with-steps (memoize (fn [n] (mapv (fn [[header scope]] (group store header scope before n)) picked)))]
      (fit (fn [[n k]]
             (cond-> (assoc base :groups (with-steps n))
               (seq more) (assoc :more_groups (subvec more 0 k))
               (< k (count more)) (assoc :more_groups_omitted (- (count more) k))))
           (concat (for [n [steps-page-size 30 20 10 5 2 1]] [n (count more)])
                   (for [k (rest (halves (count more)))] [1 k]))))))

;; Usage

(def top-runs-count
  "How many runs a `usage` reply names as the ones that spent the most tokens."
  5)
(def ^:private no-usage {:input 0 :output 0 :cached 0 :partial? false :turns 0})

(defn- add-usage [a b]
  {:input (+ (:input a) (:input b)) :output (+ (:output a) (:output b)) :cached (+ (:cached a) (:cached b))
   :partial? (or (:partial? a) (:partial? b)) :turns (+ (:turns a) (:turns b))})

(def ^:private sources
  "Where a run's own tokens count, by the origin of the message that started it. T3 waking the agent
  and another agent writing to it both count as wakes."
  {"you" :you "scheduled" :scheduled "wake" :wakes "agent" :wakes})

(defn- spent [{:keys [input output]}] (+ input output))

(defn- top-run
  "Return the summary of run `run` as a `usage` reply names it: its tokens are those it spent in the
  window, its own `entries` and its delegated tasks', instead of its lifetime's, partial too when
  `unread?`, a delegated task of it is not read yet."
  [store run entries unread?]
  (let [{subagents true own false} (group-by #(= :subagents (:source %)) entries)
        own (reduce add-usage no-usage own)
        delegated (reduce add-usage no-usage subagents)]
    (assoc (summary store run)
           :tokens (cond-> (shown-tokens own)
                     (pos? (spent delegated)) (assoc :subagents (spent delegated))
                     (or (:partial? delegated) unread?) (assoc :partial true)))))

(defn usage
  "Return the `usage` reply for the main thread from `from` to `to`, ms since the epoch. Each
  provider turn counts in the hour it started: a run's own turns under the source of its message, a
  delegated task's turns under subagents. An hour is `[hour new-input output cache-reads messages
  background]`: `hour` counts hours since the epoch, `messages` the runs that started in it, and
  `background` the new input and output of every source but the user's. The window is partial when
  a turn's counts are, when a delegated task's are not all in yet, or when it starts before the
  bridge's history of the thread."
  [{:keys [store thread]} from to]
  (let [{:keys [turns delegate-turns runs-started unread-runs]} (store/usage-window store thread from to)
        unread-delegate? (boolean (seq unread-runs))
        covered (store/kv store (covered-key thread))
        before-history? (or (nil? covered) (< from covered))
        ;; Each entry is a run's turns of an hour, with where they count.
        entries (concat (map #(assoc % :source (sources (:origin %) :you)) turns)
                        (map #(assoc % :source :subagents) delegate-turns))
        total #(reduce add-usage no-usage %)
        sum (fn [entries partial?]
              (shown-tokens (cond-> (total entries) partial? (assoc :partial? true))))
        by-hour (group-by :hour entries)
        by-run (group-by :run entries)]
    {:type "usage" :from from :to to
     :hours (vec (for [hour (sort (distinct (concat (keys by-hour) (keys runs-started))))
                       :let [in-hour (by-hour hour)
                             {:keys [input output cached]} (total in-hour)]]
                   [hour input output cached (runs-started hour 0) (spent (total (remove #(= :you (:source %)) in-hour)))]))
     :totals (sum entries (or before-history? unread-delegate?))
     :sources (into {} (for [source [:you :scheduled :subagents :wakes]]
                         [source (sum (filter #(= source (:source %)) entries)
                                      (or before-history? (and unread-delegate? (= :subagents source))))]))
     :top_runs (->> (for [[id es] by-run
                          :let [n (spent (total es))]
                          :when (pos? n)]
                      [id es n])
                    (sort-by (fn [[_ es n]] [(- n) (- (or (:ordinal (first es)) 0))]))
                    (keep (fn [[id es]] (when-let [run (store/run store id)] (top-run store run es (contains? unread-runs id)))))
                    (take top-runs-count)
                    vec)}))

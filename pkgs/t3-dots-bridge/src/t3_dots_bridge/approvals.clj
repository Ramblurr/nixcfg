(ns t3-dots-bridge.approvals
  "The Approvals tab: the main thread's requests for the user's approval, pending and past, and the
  phone's answers to them.

  The approval records [[t3-dots-bridge.t3]] reads from T3 land in the store's approvals, which
  keep the history. A request the bridge sees pending also becomes an `approval` event of the main
  chat under the request's id, so the apps show it in the chat, a phone that was away gets it in its
  replay, and the bridge pushes it. Once it is no longer pending, that event changes with it and the
  apps get `approval_resolved`.

  A context `ctx` holds `:store`, `:t3`, `:thread` (the main thread), `:publish!` (store an event,
  send it to the apps and note it for a push), `:broadcast!` (send a frame to every app) and
  `:closed!` (cancel the push of the request with the id it gets)."
  (:require [clojure.string :as str]
            [t3-dots-bridge.dots :as dots]
            [t3-dots-bridge.runs :as runs]
            [t3-dots-bridge.store :as store]
            [t3-dots-bridge.t3 :as t3]))

(def page-size 30)
(def max-title 120)
(def max-detail 240)
(def max-details
  "The most detail rows of an approval's card, such as the hooks a push runs."
  16)

(def answerable-kinds
  "The approvals the phone answers. The others, file reads, permissions, secrets, links, handoffs and
  feedback, are answered in T3."
  #{"command" "push_hooks" "mcp" "edit"})

(defn- cut [s n]
  (when s
    (let [s (str/trim (str s))]
      (if (<= (count s) n) s (str (str/trim (subs s 0 (dec n))) "…")))))

(defn- first-line [s]
  (some-> s str/trim not-empty str/split-lines first str/trim not-empty))

(defn- lines [s]
  (when s (remove str/blank? (map str/trim (str/split-lines (str s))))))

(defn- hooks-digest
  "Return the start of the key of the hook contents that T3's push hooks question names
  (`pushHooksQuestion` in handlers.ts), or nil."
  [prompt]
  (some->> prompt (re-find #"\(contents ([^()]+)\)\?\s*$") second str/trim not-empty))

(defn- scope
  "Return all that approval `approval` asks the user to allow, as label and value rows."
  [{:keys [approval-kind prompt app push-hooks url file]}]
  (let [{:keys [branch files commands]} push-hooks]
    (->> (case approval-kind
           "push_hooks" (concat [["Branch" branch]]
                                (for [file files] ["Hook file" file])
                                (for [{:keys [name command]} commands] ["Configured hook" (str name ": " command)])
                                [(if-let [digest (hooks-digest prompt)] ["Contents" digest] ["Request" prompt])])
           "command" [["Command" prompt]]
           "mcp" [["App" app] ["Request" prompt]]
           "edit" (cons ["File" file] (for [line (lines prompt)] ["Request" line]))
           ("read" "permission") (for [line (lines prompt)] ["Request" line])
           ("secret" "link") [["Address" url]]
           [])
         (keep (fn [[label value]] (when-let [v (some-> value str str/trim not-empty)] [label v])))
         vec)))

(defn- scope-id
  "Return the id of `rows`, the scope of an approval of kind `kind`: the start of its SHA-256."
  [kind rows]
  (let [digest (.digest (java.security.MessageDigest/getInstance "SHA-256")
                        (.getBytes ^String (pr-str [kind rows]) "UTF-8"))]
    (subs (.encodeToString (.withoutPadding (java.util.Base64/getUrlEncoder)) digest) 0 22)))

(defn- scope-frame [{:keys [id approval-kind]} rows]
  {:type "approval_scope" :approval_id id :kind approval-kind :rows rows :scope_id (scope-id approval-kind rows)})

(defn- answerable?
  "Whether the phone answers `approval`, whose scope is `rows`: one of [[answerable-kinds]] that is
  pending while T3 can still pass the answer to the agent, and whose scope fits in a frame."
  [{:keys [approval-kind live? status] :as approval} rows]
  (boolean (and (= "pending" status) live? (answerable-kinds approval-kind)
                (<= (runs/frame-bytes (scope-frame approval rows)) runs/max-frame-bytes))))

(defn- title [{:keys [approval-kind prompt app push-hooks label url]}]
  (let [line (first-line prompt)]
    (case approval-kind
      "push_hooks" (str "Run the push hooks for " (:branch push-hooks) "?")
      "command" (if line (str "Run " line "?") "Run a command?")
      "mcp" (or (not-empty (str/join ": " (remove nil? [app line]))) "Confirm an app's request?")
      "edit" (or line "Change files?")
      "read" (or line "Read files?")
      "permission" (or line "Grant a permission?")
      "secret" (or label "Enter a secret")
      "link" (str "Link " (or label url "a machine") "?")
      "handoff" (str "Move this thread to " (or label "another machine") "?")
      "feedback" (str "Send feedback to the T3 team" (when label (str ": " label))))))

(defn frame
  "Return the phone's view of stored approval `approval`."
  [{:keys [id run approval-kind status choice created-at decided-at reason why choices] :as approval}]
  (let [rows (scope approval)
        details (mapv (fn [[label value]] [label (cut value max-detail)]) (take max-details rows))
        complete (= details rows)
        answerable (answerable? approval rows)]
    {:approval_id id :kind approval-kind :title (cut (title approval) max-title) :explanation (cut reason max-detail)
     :details details :complete complete :scope_id (when complete (scope-id approval-kind rows))
     :why why :run run :status status :choice choice :created_at created-at :decided_at decided-at
     :answerable answerable :choices (if answerable choices [])}))

(defn- event
  "Return the main chat's `approval` event of `approval`."
  [{:keys [id created-at] :as approval}]
  (assoc (frame approval) :type "approval" :id id :chat dots/main-chat :ts (or created-at (dots/now-ms))))

(defn- resolved [{:keys [id status choice decided-at]}]
  {:type "approval_resolved" :approval_id id :status status :choice choice :decided_at decided-at})

(defn import!
  "Store approval record `record` of the main thread, as [[t3-dots-bridge.t3/subscribe!]] describes
  it, and tell the apps what changed: a request first seen pending becomes an `approval` event, a
  change to it while pending sends that event again, and its end sends `approval_resolved` and
  cancels its push. A request first seen once it has ended goes to the history only. T3 never makes
  an ended request pending again, so a pending record of an ended one, from an older read, changes
  nothing."
  [{:keys [store thread publish! broadcast! closed!]} record]
  (let [{:keys [id status] :as approval} (dissoc record :kind)]
    (store/transaction
     store
     (fn []
       (let [old (store/approval store id)
             stale? (and old (not= "pending" (:status old)) (= "pending" status))]
         (when (and (not= approval old) (not stale?))
           (store/put-approval! store thread approval)
           (when (not= "pending" status) (closed! id))
           (if-let [shown (store/event store id)]
             (let [new (merge shown (dissoc (event approval) :ts))]
               (when (not= shown new)
                 (let [stored (store/update-event! store id (constantly new))]
                   (broadcast! (if (= "pending" status) stored (resolved approval))))))
             (when (= "pending" status)
               (publish! (event approval))))))))))

(defn- history-cursor
  "Return the history position cursor `s` names, `[created id]`, or throw ex-info with `:code
  \"bad_cursor\"`."
  [s]
  (let [v (runs/decode-cursor s)]
    (if (and (sequential? v) (= 2 (count v)) (integer? (first v)) (string? (second v)))
      (vec v)
      (throw (ex-info "bad cursor" {:code "bad_cursor"})))))

(defn page
  "Return the `approvals` reply: the pending approvals, newest first, and the approvals before cursor
  `before`, or the newest when nil, newest first, at most [[page-size]] of them and fewer when the
  reply would pass the frame budget."
  [{:keys [store thread]} before]
  (let [before (some-> before history-cursor)
        pending (mapv frame (store/approvals store thread true nil page-size))]
    (runs/fit (fn [n]
                (let [rows (store/approvals store thread false before (inc n))
                      shown (take n rows)]
                  {:type "approvals" :pending pending :history (mapv frame shown)
                   :before (when (> (count rows) n) (runs/encode-cursor (::store/key (last shown))))}))
              (range page-size 0 -1))))

(defn scope-reply
  "Return the `approval_scope` reply of approval `id`: all that it asks the user to allow. Throw
  ex-info with `:code \"unknown_approval\"` when the bridge does not have it."
  [{:keys [store]} id]
  (if-let [approval (store/approval store id)]
    (scope-frame approval (scope approval))
    (throw (ex-info "unknown_approval" {:code "unknown_approval"}))))

(defn answer!
  "Answer pending approval `id` with the phone's `choice`, one T3 offers for it, through T3, when
  `shown` names the scope the request has now. The apps hear the outcome as `approval_resolved`
  once T3 reports it. Throw ex-info with the `:code` of the error that refuses the answer, and with
  `:message` when T3 refused it or could not be reached."
  [{:keys [store t3 thread]} id choice shown]
  (let [{:keys [status choices approval-kind] :as approval} (store/approval store id)
        rows (some-> approval scope)
        refuse #(throw (ex-info % {:code %}))]
    (cond
      (nil? approval) (refuse "unknown_approval")
      (not= "pending" status) (refuse "approval_closed")
      (not (answerable? approval rows)) (refuse "approval_in_t3")
      (not-any? #(= choice (:choice %)) choices) (refuse "bad_choice")
      (not= shown (scope-id approval-kind rows)) (refuse "approval_changed")
      :else (try (t3/respond! t3 thread {:request-id id :choice choice :command-id (str "dots-approval:" id ":" choice)})
                 (catch clojure.lang.ExceptionInfo e
                   (throw (ex-info (ex-message e) {:code "approval_refused" :message (ex-message e)})))))))

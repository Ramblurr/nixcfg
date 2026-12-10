(ns nixcfg.tower.tui
  "The terminal dashboard: a Briar app over Bramble and OpenTUI whose state is
  pushed from the tower service's SSE stream and rendered by `nixcfg.tower.view`.

  The SSE reader thread calls Briar's `dispatch!` directly as events arrive;
  the only writes back to the service are when Casey last looked (`/looked`)
  and dismissals (`/dismiss`). Window title uses Briar's built-in
  `:briar/window-title` effect; bell and desktop notifications run through
  `:tower/notify` using Tendril's OSC encoders."
  (:require
   [babashka.http-client :as http]
   [cheshire.core :as json]
   [clojure.string :as str]
   [nixcfg.tower.events :as events]
   [nixcfg.tower.view :as view]
   [ol.bramble.ui :as bramble-ui]
   [ol.briar :as briar]
   [ol.briar.data :as briar-data]
   [ol.briar.impl.runtime :as briar-runtime]
   [ol.briar.theme :as theme]
   [ol.tendril.escape.osc :as osc]
   [ol.tendril.event.types :as ev-types])
  (:import
   [java.net URI]
   [java.net.http HttpClient HttpClient$Version HttpRequest HttpResponse$BodyHandlers]
   [java.time Duration Instant]))

(def notify-defaults
  "What may ask for Casey's attention, before the config file's `:notify` says otherwise."
  {:title true :bell true :desktop true :focus-marks-looked true})

(def silence-seconds
  "How long the stream may say nothing, pings included, before the dashboard calls
  tower gone. The service pings every 15 seconds, so this is two missed pings and grace."
  35)

(defn desktop-form
  "Returns which notification escape to use under environment `env`: Ghostty's
  own is OSC 9, and OSC 777 is the older form other terminals take."
  [env]
  (if (or (= "ghostty" (get env "TERM_PROGRAM")) (get env "GHOSTTY_RESOURCES_DIR")) :osc9 :osc777))

(defn sse-step
  "Returns `[acc message]`, the reader's state after one line of a server-sent
  event stream and the message the line completes:
  `{:event \"state\" :data <parsed JSON>}` at a block's blank line."
  [acc line]
  (cond
    (str/starts-with? line ":")      [acc nil]
    (str/starts-with? line "event:") [(assoc acc :event (str/trim (subs line 6))) nil]
    (str/starts-with? line "data:")  [(update acc :data (fnil conj []) (str/trim (subs line 5))) nil]
    (str/blank? line)                [{} (when (:event acc)
                                           {:event (:event acc)
                                            :data  (json/parse-string (str/join "\n" (:data acc)) true)})]
    :else                            [acc nil]))

(defn initial-db
  "Returns the app's initial Briar state for the service at `url`."
  [{:keys [url client notify desktop-form now theme ui]
    :or   {client "tui" desktop-form :osc9}}]
  {:url          url
   :client       client
   :notify       (merge notify-defaults notify)
   :desktop-form desktop-form
   :state        nil
   :events       []
   :rev          0
   :first?       true
   :baseline?    false
   :title        nil
   :last-fx      {}
   :left-at      nil
   :heard-at     nil
   :now          (or now (Instant/now))
   :theme        (or theme theme/terminal)
   :ui           (merge (view/default-ui) ui)})

;; Pure state transitions

(defn- prune-pending [db]
  (let [ids (into #{} (map :id) (get-in db [:state :needs-you]))]
    (update-in db [:ui :pending-dismiss] (fn [pending] (into #{} (filter ids) pending)))))

(defn- apply-sse [db {:keys [event data]} now]
  (case event
    "snapshot"
    (let [db (-> db
                 (assoc :state (:state data) :events (:events data) :rev (:rev data 0))
                 (assoc-in [:ui :link] {:connected? true :since nil :last-msg (str now)}))]
      (cond-> db
        (:first? db)
        (-> (assoc :first? false)
            (assoc-in [:ui :looked-at]
                      (or (get-in data [:looked (keyword (:client db))])
                          (get-in db [:ui :looked-at])
                          (str now))))
        true prune-pending))

    "state"
    (prune-pending (assoc db :state (:state data) :rev (:rev data (:rev db))))

    "events"
    (update db :events #(:log (events/merge-events % (:events data))))

    db))

(defn- apply-link [db {:keys [connected? at]}]
  (if connected?
    (-> db
        (assoc :heard-at at)
        (assoc-in [:ui :link] {:connected? true :since nil :last-msg (str at)}))
    (update-in db [:ui :link]
               (fn [link]
                 {:connected? false
                  :last-msg   (:last-msg link)
                  :since      (or (:since link) (str at))}))))

(defn- apply-ping [db {:keys [at as-of source-age-s]} now]
  (let [ping-at (or (try (Instant/parse at) (catch Exception _ nil)) now)
        sources (reduce (fn [sources [k age]]
                          (if (contains? sources k)
                            (assoc-in sources [k :read-at] (str (.minusSeconds ping-at (long age))))
                            sources))
                        (get-in db [:state :sources]) source-age-s)]
    (cond-> (assoc db :heard-at now)
      (:state db) (-> (assoc-in [:state :as-of] as-of)
                      (assoc-in [:state :sources] sources)
                      (assoc-in [:ui :link] {:connected? true :since nil :last-msg (str now)})))))

(defn- reconcile
  "Checks silence timeout, keeps active section valid, computes new alerts and
  window title, and returns `(briar/with-fx db ...)` when effects are owed."
  [db ^Instant now]
  (let [baseline? (:baseline? db)
        alerted   (get-in db [:ui :alerted])
        silent?   (and (:heard-at db)
                       (get-in db [:ui :link :connected?])
                       (> (.getSeconds (Duration/between (:heard-at db) now)) silence-seconds))
        db        (cond-> (assoc db :now now)
                    silent? (assoc-in [:ui :link] {:connected? false
                                                   :since      (str (:heard-at db))
                                                   :last-msg   (get-in db [:ui :link :last-msg])}))
        live      (view/live-sections (:state db) (:events db) (:ui db))
        db        (cond-> db
                    (not (contains? (set live) (get-in db [:ui :section])))
                    (assoc-in [:ui :section] (first live)))
        state     (:state db)
        fresh     (if (and state baseline?) (view/new-alerts alerted state) [])
        db        (cond-> db
                    state (-> (assoc :baseline? true)
                              (assoc-in [:ui :alerted] (into #{} (map :id) (:needs-you state)))))
        title     (view/title state (:ui db) now)
        notify    (:notify db)
        title-fx  (when (and (:title notify) (not= title (:title db))) title)
        bells     (if (:bell notify) (count fresh) 0)
        desktop   (if (:desktop notify)
                    (mapv #(view/trunc (str (:subject %) " — " (:why %)) 120) fresh)
                    [])
        last-fx   {:title title-fx :bells bells :notify desktop}
        db        (assoc db :title title :last-fx last-fx)
        fx        (cond-> []
                    title-fx                           (conj [:briar/window-title (view/clean title-fx)])
                    (or (pos? bells) (seq desktop))    (conj [:tower/notify (:desktop-form db)
                                                              {:bells bells :notify desktop}]))]
    (if (seq fx)
      (apply briar/with-fx db fx)
      db)))

(defn- item-id [section item]
  (if (= :fleet section) (:name item) (:id item)))

(defn- move-in [db section delta]
  (let [ui   (:ui db)
        coll (get (view/items (:state db) (:events db) ui) section)]
    (if (empty? coll)
      db
      (let [[_ idx] (view/selected section coll ui)
            idx     (max 0 (min (dec (count coll)) (+ idx delta)))
            tail?   (and (= :events section) (= idx (dec (count coll))))]
        (cond-> (assoc-in db [:ui :sel section] (when-not tail? (item-id section (nth coll idx))))
          (= :events section) (assoc-in [:ui :paused?] (not tail?)))))))

(defn- cycle-section [db delta]
  (let [live (view/live-sections (:state db) (:events db) (:ui db))
        idx  (or (first (keep-indexed (fn [i s] (when (= s (get-in db [:ui :section])) i)) live)) 0)]
    (assoc-in db [:ui :section] (nth live (mod (+ idx delta) (count live))))))

(defn- cycle-filter [db]
  (let [order view/filters
        idx   (or (first (keep-indexed (fn [i f] (when (= f (get-in db [:ui :filter])) i)) order)) 0)]
    (-> db
        (assoc-in [:ui :filter] (nth order (mod (inc idx) (count order))))
        (assoc-in [:ui :sel :events] nil)
        (assoc-in [:ui :paused?] false))))

(defn- select-item [db section id]
  (let [ui      (:ui db)
        coll    (get (view/items (:state db) (:events db) ui) section)
        [cur]   (view/selected section coll ui)
        same?   (and (= section (:section ui)) (= id (when cur (item-id section cur))))
        tail?   (and (= :events section) (seq coll) (= id (:id (peek coll))))]
    (cond-> (-> db
                (assoc-in [:ui :section] section)
                (assoc-in [:ui :sel section] (when-not tail? id)))
      (= :events section) (assoc-in [:ui :paused?] (not tail?))
      same?               (update-in [:ui :detail?] not))))

(defn- dismiss [db]
  (let [ui     (:ui db)
        items  (view/needs-items (:state db) ui)
        [item] (view/selected :needs items ui)]
    (if (and (= :needs (:section ui)) item (:dismissable? item))
      (briar/with-fx (update-in db [:ui :pending-dismiss] conj (:id item))
        [:tower/post "/dismiss" {:id (:id item)} :tower/dismiss-result])
      db)))

(defn- leave [db ^Instant now]
  (if (get-in db [:notify :focus-marks-looked])
    (briar/with-fx (assoc db :left-at (str now))
      [:tower/post "/looked" {:client (:client db) :at (str now)} nil])
    db))

(defn- come-back [db]
  (cond-> db
    (and (get-in db [:notify :focus-marks-looked]) (:left-at db))
    (assoc-in [:ui :looked-at] (:left-at db))))

(defn- quit [db ^Instant now]
  (let [leave-fx (when (get-in db [:notify :focus-marks-looked])
                   [[:tower/post "/looked" {:client (:client db) :at (str now)} nil {:sync? true}]])
        next-db  (cond-> db
                   (get-in db [:notify :focus-marks-looked]) (assoc :left-at (str now)))
        title-fx (when (and (get-in next-db [:notify :title]) (:title next-db))
                   [[:briar/window-title ""]])]
    (apply briar/with-fx next-db (concat title-fx leave-fx [[:briar/quit]]))))

(defn handle
  "Pure Briar action handler for tower."
  [db [kind & args]]
  (case kind
    :tower/sse
    (let [[msg at] args
          now      (or at (Instant/now))
          db       (cond-> (assoc db :heard-at now)
                     true                    (apply-sse msg now)
                     (= "ping" (:event msg)) (apply-ping (:data msg) now))]
      (reconcile db now))

    :tower/link
    (let [[link-msg at] args
          now           (or at (Instant/now))]
      (reconcile (apply-link db link-msg) now))

    :tower/tick
    (let [[at schedule?] args
          now            (or at (Instant/now))
          res            (reconcile (update-in db [:ui :tick] inc) now)
          next-db        (if (briar-data/with-fx? res) (:db res) res)
          fx             (if (briar-data/with-fx? res) (:fx res) [])]
      (if (false? schedule?)
        res
        (apply briar/with-fx next-db (conj (vec fx) [:briar/after 200 [:tower/tick] {:key :tick}]))))

    :tower/cycle-section
    (cycle-section db (first args))

    :tower/move
    (move-in db (get-in db [:ui :section]) (first args))

    :tower/scroll-events
    (move-in (assoc-in db [:ui :section] :events) :events (first args))

    :tower/select
    (select-item db (first args) (second args))

    :tower/open-detail
    (assoc-in db [:ui :detail?] true)

    :tower/close-detail
    (assoc-in db [:ui :detail?] false)

    :tower/cycle-filter
    (if (or (= :events (get-in db [:ui :section])) (= :force (first args)))
      (cycle-filter db)
      db)

    :tower/resume-tail
    (if (or (= :events (get-in db [:ui :section])) (= :force (first args)))
      (-> db (assoc-in [:ui :paused?] false) (assoc-in [:ui :sel :events] nil))
      db)

    :tower/dismiss
    (dismiss db)

    :tower/dismiss-result
    (let [{:keys [ok? id]} (first args)]
      (cond-> db (not ok?) (update-in [:ui :pending-dismiss] disj id)))

    :tower/blur
    (leave db (or (first args) (Instant/now)))

    :tower/focus
    (come-back db)

    :tower/terminal-colors
    (let [{:keys [background foreground palette]} (first args)]
      (if (and background foreground)
        (assoc db :theme (theme/adaptive background foreground palette))
        db))

    :tower/quit
    (quit db (or (first args) (Instant/now)))

    db))

;; Briar components & keymaps

(def ^:private wheel-zone-component
  "A flexible container that translates mouse-wheel events into `:tower/scroll-events`."
  {:render (fn [{:keys [children]} _local env]
             (into [:box {:grow       1
                          :shrink     1
                          :min-height 1
                          :on         {:wheel (briar/msg env :wheel)}}]
                   children))
   :step   (fn [_local [kind] {:keys [event]}]
             (when (= :wheel kind)
               (when-let [dir (briar-data/wheel-step event)]
                 {:actions [[:tower/scroll-events (* 3 dir)]]})))})

(def keymaps
  "Tower's Briar keymaps."
  {:global {"q"           [:tower/quit]
            "C-c"         [:tower/quit]
            "TAB"         [:tower/cycle-section 1]
            "S-TAB"       [:tower/cycle-section -1]
            "j"           [:tower/move 1]
            "<down>"      [:tower/move 1]
            "k"           [:tower/move -1]
            "<up>"        [:tower/move -1]
            "<page-down>" [:tower/move 8]
            "<page-up>"   [:tower/move -8]
            "RET"         [:tower/open-detail]
            "ESC"         [:tower/close-detail]
            "f"           [:tower/cycle-filter]
            "g"           [:tower/resume-tail]
            "d"           [:tower/dismiss]}})

(def commands
  "Command docs for Briar."
  {:tower/quit          {:doc "Quit tower"}
   :tower/cycle-section {:doc "Next or previous section"}
   :tower/move          {:doc "Move selection"}
   :tower/open-detail   {:doc "Open item detail"}
   :tower/close-detail  {:doc "Close item detail"}
   :tower/cycle-filter  {:doc "Cycle event filter"}
   :tower/resume-tail   {:doc "Resume event tail"}
   :tower/dismiss       {:doc "Dismiss needs-you item"}})

;; Terminal & network effects

(defn- write-terminal! [texts]
  (locking System/out
    (doseq [text texts]
      (.write System/out (.getBytes (str text) "UTF-8")))
    (.flush System/out)))

(defn effect-texts
  "Returns the terminal escape strings for bell and desktop notifications."
  [{:keys [bells notify]} desktop-form]
  (vec (concat (repeat (or bells 0) "\u0007")
               (for [text notify]
                 (case desktop-form
                   :osc777 (osc/notify-titled "tower" (str/replace (view/clean text) ";" ","))
                   (osc/notify (view/clean text)))))))

(defn- stream-reader!
  "Follows the service's `/stream` forever, calling `dispatch!` for each SSE
  message and link change, and retrying every two seconds while away."
  [url dispatch! stop_]
  (let [client  (-> (HttpClient/newBuilder)
                    (.version HttpClient$Version/HTTP_1_1)
                    (.connectTimeout (Duration/ofSeconds 5))
                    (.build))
        request (-> (HttpRequest/newBuilder (URI/create (str url "/stream")))
                    (.GET)
                    (.build))]
    (loop []
      (when-not @stop_
        (try
          (let [reply (.send client request (HttpResponse$BodyHandlers/ofLines))]
            (when-not (= 200 (.statusCode reply))
              (throw (ex-info (str url "/stream answered " (.statusCode reply)) {})))
            (dispatch! [:tower/link {:connected? true :at (Instant/now)}])
            (loop [lines (.iterator (.body reply)) acc {}]
              (when (and (.hasNext lines) (not @stop_))
                (let [[acc message] (sse-step acc (.next lines))]
                  (when message (dispatch! [:tower/sse message]))
                  (recur lines acc))))
            (when-not @stop_
              (dispatch! [:tower/link {:connected? false :at (Instant/now)}])
              (Thread/sleep 2000)))
          (catch InterruptedException _ nil)
          (catch Exception _
            (try
              (dispatch! [:tower/link {:connected? false :at (Instant/now)}])
              (Thread/sleep 2000)
              (catch InterruptedException _ nil))))
        (recur)))))

(defn- make-fx [url stop_ thread_]
  {:tower/start-stream
   (fn [{:keys [dispatch!]}]
     (let [t (doto (Thread. #(stream-reader! url dispatch! stop_))
               (.setDaemon true)
               (.start))]
       (reset! thread_ t)))

   :tower/post
   (fn [{:keys [dispatch!]} path body result-action & [{:keys [sync?]}]]
     (let [send! (fn []
                   (let [reply (try (http/request {:method  :post
                                                   :uri     (str url path)
                                                   :headers {"Content-Type" "application/json"}
                                                   :body    (json/generate-string body)
                                                   :throw   false
                                                   :timeout (if sync? 1500 5000)})
                                    (catch Exception _ nil))]
                     (when result-action
                       (dispatch! [result-action {:ok?    (boolean (and reply (< (:status reply) 300)))
                                                  :status (:status reply)
                                                  :id     (:id body)}]))))]
       (if sync? (send!) (future (send!)))))

   :tower/notify
   (fn [_ctx form fx]
     (let [texts (effect-texts fx form)]
       (when (seq texts)
         (write-terminal! texts))))})

(defn app
  "Returns the Briar app map for tower.

  With `:live? true`, `:init` starts the SSE stream reader and the 200ms tick
  timer. Tests pass `:live? false` (the default) and drive actions directly."
  [{:keys [url live? fx] :as opts}]
  (let [db      (initial-db opts)
        stop_   (atom false)
        thread_ (atom nil)
        init    (if live?
                  (briar/with-fx db
                    [:tower/start-stream]
                    [:briar/after 200 [:tower/tick] {:key :tick}])
                  db)]
    {:init               init
     :view               view/view
     :handle             handle
     :theme              (fn [db] (:theme db))
     :on-terminal-colors [:tower/terminal-colors]
     :keymaps            keymaps
     :commands           commands
     :components         {:tower/wheel-zone wheel-zone-component}
     :fx                 (merge (make-fx url stop_ thread_) fx)
     ::stop              stop_
     ::thread            thread_}))

(defn- step-with-focus!
  "Wraps `ol.bramble.ui/step!` to forward terminal focus-in and focus-out
  events to Briar's `[:tower/focus]` and `[:tower/blur]` actions."
  [rt session events]
  (let [ended? (bramble-ui/step! session events)]
    (when-not ended?
      (doseq [ev events]
        (case (::ev-types/type ev)
          ::ev-types/focus-out (bramble-ui/post! session #(briar-runtime/deliver! rt [:tower/blur] nil))
          ::ev-types/focus-in  (bramble-ui/post! session #(briar-runtime/deliver! rt [:tower/focus] nil))
          nil)))
    ended?))

(defn run!
  "Runs the dashboard against the service at `url` until Casey quits."
  [{:keys [url config client]}]
  (let [env      (into {} (System/getenv))
        tower    (app {:url          url
                       :client       (or client "tui")
                       :notify       (:notify config)
                       :desktop-form (desktop-form env)
                       :live?        true})
        ui-app   (briar/ui-app tower)
        rt       (::briar/runtime ui-app)
        stop_    (::stop tower)
        thread_  (::thread tower)]
    (try
      (binding [*out* *err*]
        (doseq [w (::briar/key-warnings ui-app)]
          (println (:message w))))
      (bramble-ui/run-session ui-app
                              briar-runtime/open-session
                              #(step-with-focus! rt %1 %2)
                              bramble-ui/close-session!)
      (finally
        (reset! stop_ true)
        (when-let [^Thread t @thread_]
          (.interrupt t))))))

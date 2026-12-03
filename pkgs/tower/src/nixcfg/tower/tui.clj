(ns nixcfg.tower.tui
  "The terminal dashboard: a charm program whose model is the state the service pushes, drawn by
  `nixcfg.tower.view`. A reader thread follows the service's event stream into a queue the program
  drains; the only writes back are when Casey last looked and dismissals. Terminal effects the charm
  program has no command for, the title, the bell and desktop notifications, are written to the
  terminal here, each behind its `:notify` toggle in the config file."
  (:require
   [babashka.http-client :as http]
   [charm.ansi.sanitize :as san]
   [charm.message :as msg]
   [charm.program :as program]
   [cheshire.core :as json]
   [clojure.string :as str]
   [nixcfg.tower.events :as events]
   [nixcfg.tower.view :as view])
  (:import
   [java.net URI]
   [java.net.http HttpClient HttpClient$Version HttpRequest HttpResponse$BodyHandlers]
   [java.time Duration Instant]
   [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def notify-defaults
  "What may ask for Casey's attention, before the config file's `:notify` says otherwise."
  {:title true :bell true :desktop true :focus-marks-looked true})

(defn color?
  "Returns whether to draw in colour under environment `env`: not when `NO_COLOR` is set and not
  empty, and not on a dumb terminal."
  [env]
  (and (empty? (get env "NO_COLOR")) (not= "dumb" (get env "TERM"))))

(defn desktop-form
  "Returns which notification escape to use under environment `env`: Ghostty's own is OSC 9, and
  OSC 777 is the older form other terminals take."
  [env]
  (if (or (= "ghostty" (get env "TERM_PROGRAM")) (get env "GHOSTTY_RESOURCES_DIR")) :osc9 :osc777))

(defn initial-model
  "Returns the program's first model for the service at `url`. Options: `:client` names this client
  in the looked marks, `:notify` overrides [[notify-defaults]], `:color?`, `:desktop-form` and
  `:inbox` the queue the stream reader writes."
  [{:keys [url client notify color? desktop-form inbox]
    :or   {client "tui" color? true desktop-form :osc9}}]
  {:url          url
   :client       client
   :notify       (merge notify-defaults notify)
   :desktop-form desktop-form
   :inbox        (or inbox (LinkedBlockingQueue.))
   :state        nil
   :events       []
   :rev          0
   :first?       true
   :title        nil
   :fx           {}
   :looked-sent  nil
   :ui           (assoc (view/default-ui) :color? (boolean color?))})

(def silence-seconds
  "How long the stream may say nothing, pings included, before the dashboard calls tower gone.
  The service pings every 15 seconds, so this is two missed pings and grace."
  35)

(defn sse-step
  "Returns `[acc message]`, the reader's state after one line of a server-sent event stream and the
  message the line completes: `{:event \"state\" :data <parsed JSON>}` at a block's blank line, and a
  ping at once. Other lines complete nothing."
  [acc line]
  (cond
    (str/starts-with? line ": ping ") [acc {:event "ping"
                                            :data  (json/parse-string (subs line 7) true)}]
    (str/starts-with? line ":") [acc nil]
    (str/starts-with? line "event:") [(assoc acc :event (str/trim (subs line 6))) nil]
    (str/starts-with? line "data:") [(update acc :data (fnil conj []) (str/trim (subs line 5))) nil]
    (str/blank? line) [{} (when (:event acc)
                            {:event (:event acc)
                             :data  (json/parse-string (str/join "\n" (:data acc)) true)})]
    :else [acc nil]))

(defn- write-terminal! [texts]
  (locking System/out
    (doseq [text texts] (.write System/out (.getBytes (str text) "UTF-8")))
    (.flush System/out)))

(defn- effect-texts [{:keys [title bell? notify]} desktop-form]
  (vec (concat (when title [(str "\u001b]2;" (san/strip-controls title) "\u0007")])
               (when bell? ["\u0007"])
               (for [text notify]
                 (case desktop-form
                   :osc777 (str "\u001b]777;notify;tower;" (str/replace (san/strip-controls text) ";" ",") "\u0007")
                   (str "\u001b]9;" (san/strip-controls text) "\u0007"))))))

(defn- effects-cmd [model fx]
  (let [texts (effect-texts fx (:desktop-form model))]
    (when (seq texts) (program/cmd (fn [] (write-terminal! texts) nil)))))

(defn- post-cmd [model path body type]
  (program/cmd
   (fn []
     (let [reply (try (http/request {:method :post :uri (str (:url model) path)
                                     :headers {"Content-Type" "application/json"}
                                     :body   (json/generate-string body) :throw false
                                     :timeout 5000})
                      (catch Exception _ nil))]
       (when type {:type type :ok? (boolean (and reply (< (:status reply) 300)))
                   :status (:status reply) :id (:id body)})))))

(defn- mark-looked
  "Returns `model` with the divider moved to `now`, and its command: the service is told at a blur,
  a quit, or once in a while between keypresses, not on every key."
  [model ^Instant now always?]
  (if-not (get-in model [:notify :focus-marks-looked])
    [model nil]
    (let [model (assoc-in model [:ui :looked-at] (str now))
          due?  (or always? (nil? (:looked-sent model))
                    (> (.getSeconds (Duration/between (:looked-sent model) now)) 5))]
      (if due?
        [(assoc model :looked-sent now) (post-cmd model "/looked" {:client (:client model) :at (str now)} nil)]
        [model nil]))))

(defn- prune-pending [model]
  (let [ids (into #{} (map :id) (get-in model [:state :needs-you]))]
    (update-in model [:ui :pending-dismiss] (fn [pending] (into #{} (filter ids) pending)))))

(defn- apply-sse [model {:keys [event data]} now]
  (case event
    "snapshot" (let [model (-> model
                               (assoc :state (:state data) :events (:events data) :rev (:rev data 0))
                               (assoc-in [:ui :link] {:connected? true :since nil :last-msg (str now)}))]
                 (cond-> model
                   (:first? model)
                   (-> (assoc :first? false)
                       (assoc-in [:ui :alerted] (into #{} (map :id) (get-in data [:state :needs-you])))
                       (assoc-in [:ui :looked-at]
                                 (or (get-in data [:looked (keyword (:client model))])
                                     (get-in model [:ui :looked-at])
                                     (str now))))
                   true prune-pending))
    "state" (prune-pending (assoc model :state (:state data) :rev (:rev data (:rev model))))
    "events" (update model :events #(:log (events/merge-events % (:events data))))
    model))

(defn- apply-link [model {:keys [connected? at]} now]
  (if connected?
    (-> model (assoc :heard-at now)
        (assoc-in [:ui :link] {:connected? true :since nil :last-msg (str at)}))
    (update-in model [:ui :link] (fn [link] {:connected? false :last-msg (:last-msg link)
                                             :since (or (:since link) (str at))}))))

(defn- apply-ping
  "Returns `model` after a ping at `now`: heard from, the state's `as-of` and each source's read time
  moved to what the ping reports, so ages and staleness keep time while pushes stay sparse."
  [model {:keys [at as-of source-age-s]} now]
  (let [ping-at (or (try (Instant/parse at) (catch Exception _ nil)) now)
        sources (reduce (fn [sources [k age]]
                          (if (contains? sources k)
                            (assoc-in sources [k :read-at] (str (.minusSeconds ping-at (long age))))
                            sources))
                        (get-in model [:state :sources]) source-age-s)]
    (cond-> (assoc model :heard-at now)
      (:state model) (-> (assoc-in [:state :as-of] as-of)
                         (assoc-in [:state :sources] sources)
                         (assoc-in [:ui :link] {:connected? true :since nil :last-msg (str now)})))))

(defn- apply-stream
  "Returns the model after the drained stream messages `msgs` at `now`, with its effects: a title
  when the title's words changed, one bell and one notification per new needs-you item, and nothing
  for what the first snapshot already held."
  [model msgs ^Instant now]
  (let [first?  (:first? model)
        alerted (get-in model [:ui :alerted])
        model   (reduce (fn [m msg] (case (:type msg)
                                      :sse (cond-> (assoc m :heard-at now)
                                             true (apply-sse msg now)
                                             (= "ping" (:event msg)) (apply-ping (:data msg) now))
                                      :link (apply-link m msg now)
                                      m))
                        model msgs)
        silent? (and (:heard-at model) (get-in model [:ui :link :connected?])
                     (> (.getSeconds (Duration/between (:heard-at model) now)) silence-seconds))
        model   (cond-> model
                  silent? (assoc-in [:ui :link] {:connected? false
                                                 :since      (str (:heard-at model))
                                                 :last-msg   (get-in model [:ui :link :last-msg])}))
        live    (view/live-sections (:state model) (:events model) (:ui model))
        model   (cond-> model
                  (not (contains? (set live) (get-in model [:ui :section])))
                  (assoc-in [:ui :section] (first live)))
        state   (:state model)
        fresh   (if (and state (not first?)) (view/new-alerts alerted state) [])
        model   (assoc-in model [:ui :alerted] (into #{} (map :id) (:needs-you state)))
        title   (view/title state (:ui model) now)
        notify  (:notify model)
        fx      {:title  (when (and (:title notify) (not= title (:title model))) title)
                 :bell?  (boolean (and (:bell notify) (seq fresh)))
                 :notify (if (:desktop notify)
                           (mapv #(view/trunc (str (:subject %) " — " (:why %)) 120) fresh) [])}
        model   (assoc model :title title :fx fx)]
    [model (effects-cmd model fx)]))

(defn- item-id [section item] (if (= :fleet section) (:name item) (:id item)))

(defn- move [model delta]
  (let [ui      (:ui model)
        section (:section ui)
        coll    (get (view/items (:state model) (:events model) ui) section)]
    (if (empty? coll)
      model
      (let [[_ idx] (view/selected section coll ui)
            idx     (max 0 (min (dec (count coll)) (+ idx delta)))
            model   (assoc-in model [:ui :sel section] (item-id section (nth coll idx)))]
        (if (= :events section)
          (assoc-in model [:ui :paused?] (< idx (dec (count coll))))
          model)))))

(defn- cycle-section [model delta]
  (let [live (view/live-sections (:state model) (:events model) (:ui model))
        idx  (or (first (keep-indexed (fn [i s] (when (= s (get-in model [:ui :section])) i)) live)) 0)]
    (assoc-in model [:ui :section] (nth live (mod (+ idx delta) (count live))))))

(defn- cycle-filter [model]
  (let [order view/filters
        idx   (or (first (keep-indexed (fn [i f] (when (= f (get-in model [:ui :filter])) i)) order)) 0)]
    (-> model
        (assoc-in [:ui :filter] (nth order (mod (inc idx) (count order))))
        (assoc-in [:ui :sel :events] nil)
        (assoc-in [:ui :paused?] false))))

(defn- dismiss [model]
  (let [ui    (:ui model)
        items (view/needs-items (:state model) ui)
        [item] (view/selected :needs items ui)]
    (if (and (= :needs (:section ui)) item (:dismissable? item))
      [(update-in model [:ui :pending-dismiss] conj (:id item))
       (post-cmd model "/dismiss" {:id (:id item)} :dismiss-result)]
      [model nil])))

(defn- quit [model now]
  (let [[model _] (mark-looked model now true)]
    [model (program/sequence-cmds (when (and (get-in model [:notify :title]) (:title model))
                                    (effects-cmd model {:title ""}))
                                  (when (and (get-in model [:notify :focus-marks-looked])
                                             (get-in model [:ui :looked-at]))
                                    (post-cmd model "/looked" {:client (:client model)
                                                               :at     (get-in model [:ui :looked-at])} nil))
                                  program/quit-cmd)]))

(defn- key-update [model m ^Instant now]
  (let [section (get-in model [:ui :section])
        [model looked-cmd] (mark-looked model now false)]
    (cond
      (or (msg/key-match? m "q") (msg/key-match? m "ctrl+c")) (quit model now)
      (msg/key-match? m "shift+tab") [(cycle-section model -1) looked-cmd]
      (msg/key-match? m "tab") [(cycle-section model 1) looked-cmd]
      (or (msg/key-match? m "j") (msg/key-match? m "down")) [(move model 1) looked-cmd]
      (or (msg/key-match? m "k") (msg/key-match? m "up")) [(move model -1) looked-cmd]
      (msg/key-match? m "pgdown") [(move model 8) looked-cmd]
      (msg/key-match? m "pgup") [(move model -8) looked-cmd]
      (msg/key-match? m "enter") [(assoc-in model [:ui :detail?] true) looked-cmd]
      (msg/key-match? m "esc") [(assoc-in model [:ui :detail?] false) looked-cmd]
      (and (= :events section) (msg/key-match? m "f")) [(cycle-filter model) looked-cmd]
      (and (= :events section) (msg/key-match? m "g"))
      [(-> model (assoc-in [:ui :paused?] false) (assoc-in [:ui :sel :events] nil)) looked-cmd]
      (msg/key-match? m "d") (let [[model cmd] (dismiss model)]
                               [model (program/batch looked-cmd cmd)])
      :else [model looked-cmd])))

(defn- poll-cmd [inbox]
  (program/cmd
   (fn []
     (let [first-msg (.poll inbox 200 TimeUnit/MILLISECONDS)]
       {:type :inbox
        :msgs (vec (concat (when first-msg [first-msg])
                           (loop [msgs []]
                             (let [msg (.poll inbox)]
                               (if msg (recur (conj msgs msg)) msgs)))))}))))

(defn update-model
  "Returns `[model command]` after message `m` at instant `now`: keys move the selection, the detail
  and the divider; stream messages replace the state; a blur settles the divider where Casey left."
  [model m ^Instant now]
  (cond
    (= :inbox (:type m))
    (let [[model fx-cmd] (apply-stream (update-in model [:ui :tick] inc) (:msgs m) now)]
      [model (program/batch fx-cmd (poll-cmd (:inbox model)))])

    (msg/window-size? m)
    [(assoc-in model [:ui :size] [(:width m) (:height m)]) nil]

    (msg/blur? m)
    (mark-looked model now true)

    (= :dismiss-result (:type m))
    [(cond-> model (not (:ok? m)) (update-in [:ui :pending-dismiss] disj (:id m))) nil]

    (msg/key-press? m)
    (key-update model m now)

    :else [model nil]))

(defn- stream-reader!
  "Follows the service's `/stream` forever, offering each message and each link change to `inbox`,
  and trying again every two seconds while the service is away. Runs until `stop_` holds false no
  longer; start it on a daemon thread."
  [url inbox stop_]
  (let [client (-> (HttpClient/newBuilder) (.version HttpClient$Version/HTTP_1_1)
                   (.connectTimeout (Duration/ofSeconds 5)) (.build))
        request (-> (HttpRequest/newBuilder (URI/create (str url "/stream"))) (.GET) (.build))]
    (loop []
      (when-not @stop_
        (try
          (let [reply (.send client request (HttpResponse$BodyHandlers/ofLines))]
            (when-not (= 200 (.statusCode reply))
              (throw (ex-info (str url "/stream answered " (.statusCode reply)) {})))
            (.put inbox {:type :link :connected? true :at (Instant/now)})
            (loop [lines (.iterator (.body reply)) acc {}]
              (when (and (.hasNext lines) (not @stop_))
                (let [[acc message] (sse-step acc (.next lines))]
                  (when message (.put inbox (assoc message :type :sse)))
                  (recur lines acc)))))
          (catch InterruptedException _ nil)
          (catch Exception _
            (try (.put inbox {:type :link :connected? false :at (Instant/now)})
                 (Thread/sleep 2000)
                 (catch InterruptedException _ nil))))
        (recur)))))

(defn run!
  "Runs the dashboard against the service at `url` until Casey quits. `config` is tower's settings:
  its `:notify` toggles go to the program."
  [{:keys [url config client]}]
  (let [env    (into {} (System/getenv))
        colour (color? env)
        model  (initial-model {:url url :client (or client "tui") :notify (:notify config)
                               :color? colour :desktop-form (desktop-form env)})
        stop_  (atom false)
        thread (doto (Thread. #(stream-reader! url (:inbox model) stop_)) (.setDaemon true) (.start))]
    (try
      (program/run {:init            (fn [] [model (poll-cmd (:inbox model))])
                    :update          (fn [m msg] (update-model m msg (Instant/now)))
                    :view            (fn [m] (view/render-string (:state m) (:events m) (:ui m) (Instant/now)))
                    :alt-screen      true
                    :hide-cursor     true
                    :focus-reporting true
                    :sanitize        false
                    :overflow        :bottom
                    :ctrl-c          :message
                    :color-profile   (if colour :ansi256 :ascii)})
      (finally
        (reset! stop_ true)
        (.interrupt thread)))))

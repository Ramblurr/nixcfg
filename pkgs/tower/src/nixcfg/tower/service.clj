(ns nixcfg.tower.service
  "Runs `tower serve`: one thread polls the sources, works out the state and the events, keeps them, and
  pushes each change to every client over server-sent events. Clients only read, except to say when
  Casey last looked and to dismiss an item that allows it."
  (:require
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [nixcfg.tower.derive :as derive]
   [nixcfg.tower.events :as events]
   [nixcfg.tower.rules :as rules]
   [nixcfg.tower.sources :as sources]
   [org.httpkit.server :as http])
  (:import
   [java.io FileOutputStream]
   [java.time Duration Instant]))

(def snapshot-events
  "How many of the newest events a client gets when it connects."
  500)

(def ^:private ping-ms 15000)

(def dismiss-days
  "How long tower remembers a dismissal."
  7)

(defn state-of
  "Returns the state of the raw reads `raw` at `now`, with what needs Casey. `prev` holds the last items
  that needed him and `dismissed` the ids of the items he dismissed."
  [raw prev now opts dismissed]
  (let [state (derive/state raw)]
    (-> state
        (assoc :needs-you (rules/needs-you raw state prev now opts dismissed))
        (assoc-in [:sources :needs-you] (rules/freshness raw)))))

(defn step
  "Returns the world after a tick that read `raw` at `now` in `ms` milliseconds, and the events it added.
  The world is `{:rev :raw :state :events}`."
  [world raw now ms opts dismissed]
  (let [state               (assoc (state-of raw (get-in world [:state :needs-you]) now opts dismissed)
                                   :tower {:tick-ms ms})
        {:keys [log added]} (events/merge-events (:events world)
                                                 (concat (events/record-events raw state)
                                                         (events/diff-events (:state world) state now)))]
    {:world (assoc world :rev (inc (:rev world 0)) :raw raw :state state :events log)
     :added added}))

(defn- sse [event data] (str "event: " event "\ndata: " (json/generate-string data) "\n\n"))

(defn snapshot
  "Returns what a client gets first: the state, the newest events and the marks of when each client last
  looked. A nil state means tower has not finished its first tick."
  [world marks]
  {:rev    (:rev world 0)
   :state  (:state world)
   :events (vec (take-last snapshot-events (:events world)))
   :looked (:looked marks {})})

(defn- files [state-dir]
  {:events (str (fs/path state-dir "events.jsonl"))
   :marks  (str (fs/path state-dir "marks.edn"))})

(defn load-events
  "Reads the kept events, in time order, without repeats."
  [state-dir]
  (let [f (:events (files state-dir))]
    (if (fs/exists? f)
      (:log (events/merge-events [] (keep #(try (json/parse-string % true) (catch Exception _ nil))
                                          (fs/read-all-lines f))))
      [])))

(defn- log! [& parts] (binding [*out* *err*] (println (str (Instant/now)) (str/join " " parts))))

(defn- replace-file! [path text]
  (let [dir (fs/parent path)]
    (fs/create-dirs dir)
    (when (fs/directory? path {:nofollow-links true})
      (throw (ex-info "state path is a directory" {})))
    (let [tmp (fs/create-temp-file {:dir dir :posix-file-permissions "rw-------"})]
      (try
        (with-open [out (FileOutputStream. (str tmp))]
          (.write out (.getBytes text "UTF-8"))
          (.force (.getChannel out) true))
        (fs/move tmp path {:atomic-move true :replace-existing true})
        (finally (fs/delete-if-exists tmp))))))

(defn load-marks
  "Reads when each client last looked and which items Casey dismissed."
  [state-dir]
  (let [f (:marks (files state-dir))
        stored (when (fs/exists? f)
                 (try (edn/read-string (slurp f))
                      (catch Exception _ (log! "cannot read marks.edn"))))]
    (merge {:looked {} :dismissed {}} (when (map? stored) stored))))

(defn- prune [dismissed now]
  (let [cutoff (.minus now (Duration/ofDays dismiss-days))]
    (into {} (filter (fn [[_ at]]
                       (try (.isAfter (Instant/parse at) cutoff) (catch Exception _ false)))) dismissed)))

(defn- mark! [{:keys [marks state-dir]} f status]
  (locking marks
    (let [updated (-> @marks (update :dismissed prune (Instant/now)) f)]
      (try
        (replace-file! (:marks (files state-dir)) (pr-str updated))
        (reset! marks updated)
        {:status status}
        (catch Exception _
          (log! "cannot save marks.edn")
          {:status 503})))))

(defn- json-response [status body]
  {:status status :headers {"Content-Type" "application/json"} :body (json/generate-string body)})

(defn- body-json [req]
  (try (json/parse-string (slurp (:body req)) true) (catch Exception _ nil)))

(defn- disconnect! [clients ch]
  (swap! clients disj ch)
  (http/close ch))

(defn- send! [clients ch frame]
  (try
    (when-not (http/send! ch frame false)
      (disconnect! clients ch))
    (catch java.io.IOException _
      (disconnect! clients ch))))

(defn- state-content [state]
  (when state
    (-> state
        (dissoc :as-of :tower)
        (update :sources update-vals #(dissoc % :read-at))
        (update-in [:health :serve] dissoc :ms))))

(defn- publish! [{:keys [world clients]} next-world added]
  (locking clients
    (let [changed? (not= (state-content (:state @world)) (state-content (:state next-world)))]
      (reset! world next-world)
      (when (and (seq @clients) (or changed? (seq added)))
        (let [frame (str (when changed? (sse "state" (select-keys next-world [:rev :state])))
                         (when (seq added) (sse "events" {:events added})))]
          (doseq [ch @clients] (send! clients ch frame)))))))

(defn- stream [{:keys [world marks clients]} req]
  (http/as-channel req
                   {:on-open  (fn [ch]
                                (locking clients
                                  (swap! clients conj ch)
                                  (send! clients ch {:status 200
                                                     :headers {"Content-Type" "text/event-stream"
                                                               "Cache-Control" "no-cache"}
                                                     :body (sse "snapshot" (snapshot @world @marks))})))
                    :on-close (fn [ch _] (swap! clients disj ch))}))

(defn- looked! [svc req]
  (let [{:keys [client at]} (body-json req)]
    (if (and (string? client) (not (str/blank? client)) (inst? (try (Instant/parse at) (catch Exception _ nil))))
      (mark! svc #(assoc-in % [:looked client] at) 204)
      (json-response 400 {:error "send {\"client\": \"<name>\", \"at\": \"<ISO instant>\"}"}))))

(defn- dismiss! [{:keys [world] :as svc} req]
  (let [{:keys [id]} (body-json req)
        item         (some #(when (= id (:id %)) %) (get-in @world [:state :needs-you]))]
    (cond
      (nil? item)                (json-response 404 {:error (str "no item " id " needs you")})
      (not (:dismissable? item)) (json-response 409 {:error (str id " clears only when its cause does")})
      :else                      (mark! svc #(assoc-in % [:dismissed id] (str (Instant/now))) 202))))

(defn- local-write [f svc {:keys [headers] :as req}]
  (let [{:strs [host origin content-type]} headers]
    (cond
      (not (and (re-matches #"(?:127\.0\.0\.1|localhost)(?::\d+)?" (str host))
                (or (nil? origin) (= origin (str "http://" host)))))
      (json-response 403 {:error "local origin required"})
      (not= "application/json" (some-> content-type (str/split #";" 2) first str/trim str/lower-case))
      (json-response 415 {:error "application/json required"})
      :else (f svc req))))

(defn handler
  "Returns the HTTP handler of service `svc`."
  [svc]
  (fn [{:keys [request-method uri] :as req}]
    (case [request-method uri]
      [:get "/stream"]   (if (:websocket? req) (json-response 400 {:error "SSE required"}) (stream svc req))
      [:get "/state"]    (json-response 200 (snapshot @(:world svc) @(:marks svc)))
      [:post "/looked"]  (local-write looked! svc req)
      [:post "/dismiss"] (local-write dismiss! svc req)
      (json-response 404 {:error "GET /stream, GET /state, POST /looked, POST /dismiss"}))))

(defn tick!
  "Reads the sources once with `read-raw`, updates the world, keeps the new events and pushes the change."
  [{:keys [world marks clients state-dir opts read-raw]}]
  (let [start     (System/nanoTime)
        now       (Instant/now)
        raw       (read-raw (:raw @world) now)
        ms        (quot (- (System/nanoTime) start) 1000000)
        dismissed (set (keys (prune (:dismissed @marks) now)))
        {next-world :world added :added} (step @world raw now ms opts dismissed)
        dirty? (or (:events-dirty? next-world) (seq added))
        next-world (assoc next-world :events-dirty? (boolean dirty?))]
    (publish! {:world world :clients clients} next-world added)
    (when dirty?
      (try
        (replace-file! (:events (files state-dir))
                       (str (str/join "\n" (map json/generate-string (:events next-world))) "\n"))
        (swap! world assoc :events-dirty? false)
        (catch Exception _ (log! "cannot save events.jsonl; will retry"))))
    @world))

(defn- poll-loop! [svc]
  (while (not (.isInterrupted (Thread/currentThread)))
    (try (tick! svc) (catch InterruptedException e (throw e))
         (catch Exception e (log! "tick failed:" (str e))))
    (Thread/sleep (long (* 1000 (:poll-seconds svc))))))

(defn- heartbeat-loop! [{:keys [world clients]} interval-ms]
  (loop []
    (Thread/sleep (long interval-ms))
    (locking clients
      (when (seq @clients)
        (let [now   (Instant/now)
              state (:state @world)
              ages  (into {} (keep (fn [[source {:keys [read-at]}]]
                                     (when read-at
                                       [source (.getSeconds (Duration/between (Instant/parse read-at) now))])))
                          (:sources state))
              frame (str ": ping " (json/generate-string {:at (str now) :as-of (:as-of state) :source-age-s ages}) "\n\n")]
          (doseq [ch @clients] (send! clients ch frame)))))
    (recur)))

(defn- daemon! [f]
  (doto (Thread. #(try (f) (catch InterruptedException _)))
    (.setDaemon true)
    (.start)))

(defn start!
  "Starts the service on `port` of 127.0.0.1 and its poll thread. `read-raw` takes the last raw reads and
  the time and returns the new ones. Returns the service, which `stop!` ends."
  [{:keys [port state-dir read-raw opts poll-seconds heartbeat-ms]
    :or {heartbeat-ms ping-ms}}]
  (let [svc    {:world        (atom {:rev 0 :raw {} :state nil :events (load-events state-dir)})
                :marks        (atom (load-marks state-dir))
                :clients      (atom #{})
                :state-dir    state-dir
                :read-raw     read-raw
                :opts         opts
                :poll-seconds poll-seconds}
        server (http/run-server (handler svc) {:ip "127.0.0.1" :port port :max-body 8192 :legacy-return-value? false})
        thread (daemon! #(poll-loop! svc))
        heartbeat (daemon! #(heartbeat-loop! svc heartbeat-ms))]
    (log! "tower serving on 127.0.0.1:" (http/server-port server))
    (assoc svc :server server :thread thread :heartbeat heartbeat)))

(defn stop!
  "Stops service `svc`."
  [{:keys [server thread heartbeat]}]
  (.interrupt thread)
  (.interrupt heartbeat)
  @(http/server-stop! server))

(defn live-reader
  "Returns a reader of the live sources with settings `config`."
  [config]
  (fn [prev now] (sources/tick! prev config now)))

(defn- refresh
  "Returns recorded raw reads `raw` as if read at `now`: every source that did not fail was read now."
  [raw now]
  (-> raw
      (assoc :at (str now))
      (update :sources update-vals #(if (:ok? %) (assoc % :read-at (str now)) %))))

(defn- scenario-tick [base {:keys [set fail]}]
  (reduce (fn [raw k] (update-in raw [:sources k] assoc :ok? false :error "fake: connection refused"))
          (reduce (fn [raw [path v]] (assoc-in raw path v)) base set)
          fail))

(defn fake-reader
  "Returns a reader that replays scenario file `file`: `{:base \"<snapshot>.json\" :ticks [{:set {path v}
  :fail [source]}]}`, one tick per poll, staying on the last. The base path is relative to the file."
  [file]
  (let [{:keys [base ticks]} (edn/read-string (slurp file))
        base                 (json/parse-string (slurp (str (fs/path (fs/parent file) base))) true)
        n                    (atom -1)]
    (fn [prev now]
      (let [i    (min (swap! n inc) (dec (count ticks)))
            tick (nth ticks i)
            raw  (refresh (scenario-tick base tick) now)]
        (reduce (fn [raw k] (assoc-in raw [:sources k :read-at] (get-in prev [:sources k :read-at])))
                raw (:fail tick))))))

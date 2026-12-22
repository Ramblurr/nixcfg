(ns ts-broker.runtime
  "Opt-in runtime wiring and lifecycle for ward connectors inside ts-broker.

  Wires the reviewed definitions, canonical Google Web OAuth client,
  [[ts-broker.coordinator]], [[ts-broker.setup]] registry,
  [[ts-broker.discovery]] starter, and the read-only connector, setup,
  and authorization unix sockets. Every subsystem is off by default.

  Optional credential or socket failures fail closed with sanitized
  diagnostics so ordinary decisions, the UI, and static credentials keep
  running. Production code never overrides Google's fixed endpoints and
  never accepts raw secrets on the command line or emits them in logs,
  status maps, or errors.

  [[stop!]] drains discovery workers and every connector socket before
  releasing the setup registry and throws `:ts-broker.listener/drain-timeout`
  when active work remains so callers leave the store open until drained."
  (:require
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [clojure.string :as str]
   [ts-broker.authorize-socket :as authorize-socket]
   [ts-broker.connector :as connector]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.discovery :as discovery]
   [ts-broker.listener :as listener]
   [ts-broker.oauth :as oauth]
   [ts-broker.setup :as setup])
  (:import
   [java.io StringReader]
   [java.nio ByteBuffer]
   [java.nio.charset CodingErrorAction StandardCharsets]
   [java.nio.file Files LinkOption OpenOption Path]
   [java.time Instant]
   [java.util.concurrent ExecutorService TimeUnit]))

(def default-connector-peer "household-swamp")
(def default-setup-peer "household-swamp")
(def default-authorize-peer "ts-egress")

(def ^:private max-google-client-bytes 65536)
(def ^:private max-discovery-token-bytes 8192)

(def ^:private peer-user-re #"[a-zA-Z0-9._-]{1,64}")
(def ^:private credential-value-re #"[\x{21}-\x{7e}]{1,512}")
(def ^:private discovery-token-re #"[\x{21}-\x{7e}]{1,4096}")
(def ^:private origin-re #"https://[a-z0-9](?:[a-z0-9.-]*[a-z0-9])?")

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(def ^:private opt-in-keys
  [:connector-socket
   :setup-socket
   :authorize-socket
   :google-origin
   :google-client-file
   :swamp-url
   :discovery-token-file])

(defn enabled?
  "Returns true when any connector runtime option is configured in `opts`."
  [opts]
  (boolean (or (some #(some? (get opts %)) opt-in-keys)
               (true? (:google-consent opts)))))

(defn canonical-path
  "Returns a normalized absolute path string for `p` (resolving symlinks
  on `p` or its parent directory when present), or nil when `p` is not a
  valid non-blank path."
  [p]
  (when (and (string? p) (not (str/blank? p)))
    (try
      (let [path (.normalize (.toAbsolutePath (Path/of p (into-array String []))))
            parent (.getParent path)]
        (str (cond
               (Files/exists path (into-array LinkOption []))
               (.toRealPath path (into-array LinkOption []))

               (and parent (Files/exists parent (into-array LinkOption [])))
               (.resolve (.toRealPath parent (into-array LinkOption [])) (.getFileName path))

               :else
               path)))
      (catch Exception _ nil))))

(defn- decode-utf8 [^bytes bs]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap bs)))
    (catch Exception _ nil)))

(defn- parse-json-object [s]
  (when (string? s)
    (try
      (binding [factory/*json-factory* strict-json]
        (let [[m & more] (doall (json/parsed-seq (StringReader. s)))]
          (when (and (map? m) (empty? more)) m)))
      (catch Exception _ nil))))

(defn- read-bounded-utf8 [path max-bytes]
  (if-not (and (string? path) (not (str/blank? path)))
    {:error :missing_file}
    (try
      (let [p (Path/of path (into-array String []))]
        (cond
          (not (Files/exists p (into-array LinkOption []))) {:error :missing_file}
          (not (Files/isRegularFile p (into-array LinkOption []))) {:error :unreadable}
          :else
          (with-open [in (Files/newInputStream p (into-array OpenOption []))]
            (let [buf (.readNBytes in (inc (long max-bytes)))]
              (if (> (alength buf) max-bytes)
                {:error :too_large}
                (if-let [text (decode-utf8 buf)]
                  {:text text}
                  {:error :invalid_utf8}))))))
      (catch Exception _
        {:error :unreadable}))))

(defn- valid-origin? [origin]
  (and (string? origin)
       (boolean (re-matches origin-re origin))
       (not (str/includes? origin ".."))))

(defn- valid-peer? [peer]
  (and (string? peer) (boolean (re-matches peer-user-re peer))))

(defn load-google-client
  "Loads a [[ts-broker.oauth/client]] from Google's canonical Web OAuth
  client JSON file at `:google-client-file` for `:google-origin`.

  Requires a top-level `web` object with non-empty `client_id` and
  `client_secret` and a `redirect_uris` list containing the exact
  callback `<google-origin>/oauth/google/callback`. Ignores endpoint URLs
  in the file and always uses Google's fixed production endpoints.
  Returns `{:client c}` or `{:error reason}` without quoting secrets or
  file contents."
  [{:keys [google-origin google-client-file]}]
  (if-not (valid-origin? google-origin)
    {:error :invalid_origin}
    (let [{:keys [text error]} (read-bounded-utf8 google-client-file max-google-client-bytes)]
      (if error
        {:error error}
        (if-let [parsed (parse-json-object text)]
          (let [web (get parsed "web")
                client-id (when (map? web) (get web "client_id"))
                client-secret (when (map? web) (get web "client_secret"))
                redirect-uris (when (map? web) (get web "redirect_uris"))
                expected-redirect (str google-origin "/oauth/google/callback")]
            (cond
              (not (map? web))
              {:error :missing_web}

              (not (and (string? client-id) (re-matches credential-value-re client-id)
                        (string? client-secret) (re-matches credential-value-re client-secret)))
              {:error :invalid_credentials}

              (not (and (sequential? redirect-uris)
                        (every? string? redirect-uris)
                        (some #(= expected-redirect %) redirect-uris)))
              {:error :redirect_mismatch}

              :else
              (try
                {:client (oauth/client {:client-id     client-id
                                        :client-secret (oauth/secret client-secret)
                                        :origin        google-origin})}
                (catch Exception _
                  {:error :invalid_client}))))
          {:error :invalid_json})))))

(defn- validate-discovery-token-file [path shared-credential-paths]
  (if-not (and (string? path) (not (str/blank? path)))
    {:error :missing_token_file}
    (let [canon (canonical-path path)]
      (cond
        (nil? canon) {:error :unreadable}
        (contains? shared-credential-paths canon) {:error :shared_credential_file}
        :else
        (let [{:keys [text error]} (read-bounded-utf8 path max-discovery-token-bytes)]
          (cond
            (= :missing_file error) {:error :missing_token_file}
            error {:error error}
            (re-matches discovery-token-re (str/trim text)) {:ok true}
            :else {:error :invalid_token_file}))))))

(defn- log-disabled! [component reason]
  (binding [*out* *err*]
    (println (str "ts-broker: connectors " (name component) " disabled (" (name reason) ")"))))

(defn- bind-failure-reason [e]
  (case (:type (ex-data e))
    ::listener/unsafe-socket-path :unsafe_socket_path
    ::listener/socket-in-use      :socket_in_use
    :bind_failed))

(defn- claim-socket [claimed path]
  (let [canon (canonical-path path)]
    (cond
      (nil? canon) {:error :invalid_socket}
      (contains? claimed canon) {:error :socket_collision}
      :else {:ok canon :claimed (conj claimed canon)})))

(defn- start-google [store clock opts reserved-credentials]
  (if-not (or (some? (:google-origin opts))
              (some? (:google-client-file opts))
              (true? (:google-consent opts)))
    {:status {:state :disabled}}
    (let [client-canon (canonical-path (:google-client-file opts))]
      (if (and client-canon (contains? reserved-credentials client-canon))
        (do (log-disabled! :google :shared_credential_file)
            {:status {:state :failed :reason :shared_credential_file}})
        (let [{:keys [client error]} (load-google-client opts)]
          (if error
            (do (log-disabled! :google error)
                {:status {:state :failed :reason error}})
            (let [consent? (true? (:google-consent opts))
                  coord (coordinator/coordinator store client {:consent? consent? :clock clock})]
              {:oauth       client
               :coordinator coord
               :status      {:state :running :consent? consent?}})))))))

(defn- start-connector [store definitions configured? opts claimed]
  (if-not (some? (:connector-socket opts))
    {:status {:state :disabled} :claimed claimed}
    (let [peer (or (:connector-peer-user opts) default-connector-peer)]
      (if-not (valid-peer? peer)
        (do (log-disabled! :connector :invalid_peer)
            {:status {:state :failed :reason :invalid_peer} :claimed claimed})
        (let [{:keys [error] next-claimed :claimed} (claim-socket claimed (:connector-socket opts))]
          (if error
            (do (log-disabled! :connector error)
                {:status {:state :failed :reason error} :claimed claimed})
            (try
              {:server  (connector/start! store (:connector-socket opts)
                                          {:peer-user   peer
                                           :definitions definitions
                                           :configured? configured?})
               :status  {:state :running}
               :claimed next-claimed}
              (catch Exception e
                (let [reason (bind-failure-reason e)]
                  (log-disabled! :connector reason)
                  {:status {:state :failed :reason reason} :claimed claimed})))))))))

(defn- start-setup-server [registry opts claimed]
  (if-not (some? (:setup-socket opts))
    {:status {:state :disabled} :claimed claimed}
    (let [peer (or (:setup-peer-user opts) default-setup-peer)]
      (if-not (valid-peer? peer)
        (do (log-disabled! :setup :invalid_peer)
            {:status {:state :failed :reason :invalid_peer} :claimed claimed})
        (let [{:keys [error] next-claimed :claimed} (claim-socket claimed (:setup-socket opts))]
          (if error
            (do (log-disabled! :setup error)
                {:status {:state :failed :reason error} :claimed claimed})
            (try
              {:server  (setup/start! registry (:setup-socket opts) {:peer-user peer})
               :status  {:state :running}
               :claimed next-claimed}
              (catch Exception e
                (let [reason (bind-failure-reason e)]
                  (log-disabled! :setup reason)
                  {:status {:state :failed :reason reason} :claimed claimed})))))))))

(defn- start-discovery [registry setup-server opts reserved-credentials]
  (if-not (or (some? (:swamp-url opts)) (some? (:discovery-token-file opts)))
    {:status {:state :disabled}}
    (cond
      (nil? setup-server)
      (do (log-disabled! :discovery :setup_socket_unavailable)
          {:status {:state :failed :reason :setup_socket_unavailable}})

      (not (and (string? (:swamp-url opts)) (not (str/blank? (:swamp-url opts)))))
      (do (log-disabled! :discovery :missing_swamp_url)
          {:status {:state :failed :reason :missing_swamp_url}})

      :else
      (let [{:keys [error]} (validate-discovery-token-file (:discovery-token-file opts) reserved-credentials)]
        (if error
          (do (log-disabled! :discovery error)
              {:status {:state :failed :reason error}})
          (try
            {:starter (discovery/starter registry {:swamp-url  (:swamp-url opts)
                                                   :token-file (:discovery-token-file opts)})
             :status  {:state :running}}
            (catch Exception _
              (log-disabled! :discovery :invalid_config)
              {:status {:state :failed :reason :invalid_config}})))))))

(defn- start-authorize [store definitions registry coord opts claimed]
  (if-not (some? (:authorize-socket opts))
    {:status {:state :disabled} :claimed claimed}
    (let [peer (or (:authorize-peer-user opts) default-authorize-peer)
          {:keys [error] next-claimed :claimed} (claim-socket claimed (:authorize-socket opts))]
      (cond
        (nil? coord)
        (do (when-not error
              (listener/cleanup-stale-socket! (Path/of (:authorize-socket opts) (into-array String []))))
            (log-disabled! :authorize :google_unconfigured)
            {:status {:state :failed :reason :google_unconfigured} :claimed claimed})

        (not (valid-peer? peer))
        (do (log-disabled! :authorize :invalid_peer)
            {:status {:state :failed :reason :invalid_peer} :claimed claimed})

        error
        (do (log-disabled! :authorize error)
            {:status {:state :failed :reason error} :claimed claimed})

        :else
        (try
          {:server  (authorize-socket/start! {:store       store
                                              :definitions definitions
                                              :registry    registry
                                              :coordinator coord}
                                             (:authorize-socket opts)
                                             {:peer-user peer})
           :status  {:state :running}
           :claimed next-claimed}
          (catch Exception e
            (let [reason (bind-failure-reason e)]
              (log-disabled! :authorize reason)
              {:status {:state :failed :reason reason} :claimed claimed})))))))

(defn handoff
  "Returns the sanitized runtime handoff map exposed to future
  authenticated UI pages and actions via `ctx` under `:connectors`.
  Holds no raw listener handles, tokens, or secrets."
  [{:keys [enabled? definitions coordinator setup-registry discovery status]}]
  {:enabled?           (boolean enabled?)
   :google-configured? (some? coordinator)
   :consent-enabled?   (boolean (and coordinator (:consent? coordinator)))
   :definitions        definitions
   :coordinator        coordinator
   :setup-registry     setup-registry
   :discovery          discovery
   :status             status})

(defn- await-executor! [^ExecutorService exec ^long deadline-ns]
  (if (or (nil? exec) (.isTerminated exec))
    true
    (let [left-ns (max 0 (- deadline-ns (System/nanoTime)))]
      (if (zero? left-ns)
        (.isTerminated exec)
        (try
          (.awaitTermination exec left-ns TimeUnit/NANOSECONDS)
          (catch InterruptedException _
            (.interrupt (Thread/currentThread))
            false))))))

(defn- stop-discovery! [starter wait-ms failures]
  (when starter
    (let [deadline-ns (+ (System/nanoTime) (* (long wait-ms) 1000000))]
      (try
        (discovery/stop! starter)
        (when-not (and (await-executor! (:timer starter) deadline-ns)
                       (await-executor! (:workers starter) deadline-ns))
          (swap! failures conj {:component :discovery :type ::listener/drain-timeout}))
        (catch Exception e
          (swap! failures conj {:component :discovery :type (or (:type (ex-data e)) ::stop-failed)}))))))

(defn- stop-listener! [component server opts failures]
  (when server
    (try
      (if opts
        (listener/stop! server opts)
        (listener/stop! server))
      (catch Exception e
        (swap! failures conj {:component component
                              :type      (or (:type (ex-data e)) ::stop-failed)
                              :state     (ex-data e)})))))

(defn- stop-authorize! [server opts failures]
  (when server
    (try
      (if opts
        (authorize-socket/stop! server opts)
        (authorize-socket/stop! server))
      (catch Exception e
        (swap! failures conj {:component :authorize
                              :type      (or (:type (ex-data e)) ::stop-failed)
                              :state     (ex-data e)})))))

(defn- drain-coordinator!
  "Single integration site for the coordinator refresh drain boundary.
  Marks the coordinator stopping and drains all foreground calls,
  background token acquisitions, rotating refresh commits, and
  revocations before the setup registry and store close."
  [coord opts failures]
  (when coord
    (coordinator/begin-stop! coord)
    (try
      (coordinator/stop! coord (when opts (select-keys opts [:stop-timeout-ms])))
      (catch clojure.lang.ExceptionInfo e
        (swap! failures conj {:component :coordinator
                              :type      (or (:type (ex-data e)) ::stop-failed)
                              :state     (ex-data e)}))
      (catch Exception _
        (swap! failures conj {:component :coordinator
                              :type      ::stop-failed})))))

(defn stop!
  "Stops every running connector subsystem in deterministic order: marks
  the coordinator stopping immediately, drains discovery and all
  connector sockets (including authorization check reads), drains active
  coordinator work (including rotating refresh commits), and only then
  stops the setup registry. Idempotent once drained.

  Throws `ex-info` with `:type :ts-broker.listener/drain-timeout` when
  any subsystem still has active work, leaving the setup registry open
  for active consumers so callers do not close the store before draining."
  ([rt] (stop! rt nil))
  ([{:keys [discovery authorize-server coordinator setup-server connector-server setup-registry]} opts]
   (let [wait-ms (long (or (:stop-timeout-ms opts) 5000))
         failures (atom [])]
     (when coordinator
       (coordinator/begin-stop! coordinator))
     (stop-discovery! discovery wait-ms failures)
     (stop-authorize! authorize-server opts failures)
     (stop-listener! :setup setup-server opts failures)
     (stop-listener! :connector connector-server opts failures)
     (drain-coordinator! coordinator opts failures)
     (when (and setup-registry (empty? @failures))
       (let [deadline-ns (+ (System/nanoTime) (* wait-ms 1000000))]
         (setup/stop! setup-registry)
         (when-not (await-executor! (:timer setup-registry) deadline-ns)
           (swap! failures conj {:component :setup-registry :type ::listener/drain-timeout}))))
     (when (seq @failures)
       (throw (ex-info (str "connectors: stop timed out with active work remaining: "
                            (str/join ", " (map (comp name :component) @failures)))
                       {:type     ::listener/drain-timeout
                        :failures @failures})))
     nil)))

(defn start!
  "Starts opted-in ward connector subsystems for `store` and returns the
  runtime handle for [[handoff]] and [[stop!]]. When no connector option
  is configured, starts nothing and returns a disabled handle.

  Optional credential or socket failures fail closed with sanitized
  diagnostics instead of throwing."
  [store {:keys [clock definitions reserved-sockets reserved-credential-files]
          :or   {clock                     #(Instant/now)
                 definitions               #{}
                 reserved-sockets          #{}
                 reserved-credential-files #{}}
          :as   opts}]
  (let [defs (set definitions)]
    (if-not (enabled? opts)
      {:enabled?    false
       :definitions defs
       :status      {:google    {:state :disabled}
                     :connector {:state :disabled}
                     :setup     {:state :disabled}
                     :discovery {:state :disabled}
                     :authorize {:state :disabled}}}
      (let [started (atom {})]
        (try
          (let [google-res (start-google store clock opts reserved-credential-files)
                coord (:coordinator google-res)
                google-canon (canonical-path (:google-client-file opts))
                cred-paths (cond-> (set reserved-credential-files)
                             google-canon (conj google-canon))
                needs-registry? (or (some? (:setup-socket opts))
                                    (some? (:authorize-socket opts))
                                    (some? (:swamp-url opts))
                                    (some? (:discovery-token-file opts)))
                registry (when needs-registry?
                           (let [reg (setup/registry store defs {:clock clock})]
                             (swap! started assoc :setup-registry reg)
                             reg))
                conn-res (start-connector store defs (some? coord) opts (set reserved-sockets))
                _ (when-let [s (:server conn-res)] (swap! started assoc :connector-server s))
                setup-res (start-setup-server registry opts (:claimed conn-res))
                _ (when-let [s (:server setup-res)] (swap! started assoc :setup-server s))
                disc-res (start-discovery registry (:server setup-res) opts cred-paths)
                _ (when-let [d (:starter disc-res)] (swap! started assoc :discovery d))
                auth-res (start-authorize store defs registry coord opts (:claimed setup-res))
                _ (when-let [s (:server auth-res)] (swap! started assoc :authorize-server s))
                live-registry (if (and registry
                                       (nil? (:server setup-res))
                                       (nil? (:server auth-res))
                                       (nil? (:starter disc-res)))
                                (do (setup/stop! registry)
                                    (swap! started dissoc :setup-registry)
                                    nil)
                                registry)]
            {:enabled?         true
             :definitions      defs
             :oauth            (:oauth google-res)
             :coordinator      coord
             :setup-registry   live-registry
             :discovery        (:starter disc-res)
             :connector-server (:server conn-res)
             :setup-server     (:server setup-res)
             :authorize-server (:server auth-res)
             :status           {:google    (:status google-res)
                                :connector (:status conn-res)
                                :setup     (:status setup-res)
                                :discovery (:status disc-res)
                                :authorize (:status auth-res)}})
          (catch Throwable t
            (try (stop! @started) (catch Exception _ nil))
            (throw t)))))))

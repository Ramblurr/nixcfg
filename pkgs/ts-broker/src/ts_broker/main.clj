(ns ts-broker.main
  "Command line entry point of ts-broker."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [babashka.http-client :as http-client]
   [clojure.string :as str]
   [ts-broker.accounts :as accounts]
   [ts-broker.actions]
   [ts-broker.connect :as connect]
   [ts-broker.connections]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.http :as http]
   [ts-broker.lib :as lib]
   [ts-broker.listener :as listener]
   [ts-broker.pages :as pages]
   [ts-broker.picker :as picker]
   [ts-broker.runtime :as runtime]
   [ts-broker.socket :as socket]
   [ts-broker.store :as store])
  (:import
   [java.time Instant]
   [java.util.concurrent ScheduledThreadPoolExecutor TimeUnit]))

(def spec
  {:db                   {:desc    "SQLite database file"
                          :coerce  :string
                          :default "/var/lib/ts-broker/broker.db"}
   :socket               {:desc    "Unix socket for decide requests"
                          :coerce  :string
                          :default "/run/ts-broker/decide.sock"}
   :ui-socket            {:desc    "Unix socket of the UI, for ts-plug"
                          :coerce  :string
                          :default "/run/ts-broker/ui/ui.sock"}
   :members              {:desc   "JSON file of the member table: Tailscale logins to member IDs, and admins. Without it no one reaches the UI"
                          :coerce :string}
   :connect-url          {:desc   "1Password Connect URL for the catalog"
                          :coerce :string}
   :connect-proxy        {:desc   "Unix socket of the HTTP proxy that Connect requests go through"
                          :coerce :string}
   :connect-token-file   {:desc   "File with the Connect token (default: the op-connect-token systemd credential)"
                          :coerce :string}
   :connector-socket     {:desc   "Optional unix socket for household Swamp read-only connector queries (off by default)"
                          :coerce :string}
   :connector-peer-user  {:desc    "Exact unix peer user for --connector-socket"
                          :coerce  :string
                          :default runtime/default-connector-peer}
   :setup-socket         {:desc   "Optional unix socket for household Swamp calendar discovery reports (off by default)"
                          :coerce :string}
   :setup-peer-user      {:desc    "Exact unix peer user for --setup-socket"
                          :coerce  :string
                          :default runtime/default-setup-peer}
   :authorize-socket     {:desc   "Optional unix socket for ts-egress Calendar authorization requests (off by default)"
                          :coerce :string}
   :authorize-peer-user  {:desc    "Exact unix peer user for --authorize-socket"
                          :coerce  :string
                          :default runtime/default-authorize-peer}
   :google-origin        {:desc   "Optional HTTPS origin of the broker for Google OAuth callbacks (off by default)"
                          :coerce :string}
   :google-client-file   {:desc   "Optional canonical Google Web OAuth client JSON file (off by default)"
                          :coerce :string}
   :google-consent       {:desc    "Allow starting Google consent flows when Google OAuth is configured"
                          :coerce  :boolean
                          :default false}
   :swamp-url            {:desc   "Optional loopback household Swamp base URL (http://127.0.0.1:<port>) for setup discovery"
                          :coerce :string}
   :discovery-token-file {:desc   "Optional separate credential file with the user:ts-broker-setup bearer token"
                          :coerce :string}})

(def ^:private option-order
  [:db :socket :ui-socket :members :connect-url :connect-proxy :connect-token-file
   :connector-socket :connector-peer-user
   :setup-socket :setup-peer-user
   :authorize-socket :authorize-peer-user
   :google-origin :google-client-file :google-consent
   :swamp-url :discovery-token-file])

(def ^:private connector-opt-keys
  [:connector-socket :connector-peer-user
   :setup-socket :setup-peer-user
   :authorize-socket :authorize-peer-user
   :google-origin :google-client-file :google-consent
   :swamp-url :discovery-token-file])

(def usage
  (str "Usage: ts-broker serve [options]\n"
       "       ts-broker downgrade [--db file]\n\n"
       "serve answers ts-egress decide requests on a unix socket and serves the\n"
       "members' accounts and the administration UI on another. It upgrades an\n"
       "older database in place. Optional ward connector sockets and Google\n"
       "OAuth wiring stay off unless explicitly configured.\n\n"
       "downgrade returns a stopped broker's database to the schema of the\n"
       "previous release, so that it can start again. It refuses while a Google\n"
       "account is connected or awaits revocation.\n\nOptions:\n"
       (cli/format-opts {:spec spec :order option-order})
       "\n"))

(def datastar-url
  "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.4/bundles/datastar.js")

(defn- datastar-js
  "Returns the Datastar bundle from the file in `TS_BROKER_DATASTAR`, which
  the package sets, or from the CDN."
  []
  (if-let [path (System/getenv "TS_BROKER_DATASTAR")]
    (slurp path)
    (:body (http-client/get datastar-url {:timeout 10000}))))

(defn- token-file [opts]
  (or (:connect-token-file opts)
      (some-> (System/getenv "CREDENTIALS_DIRECTORY") (fs/path "op-connect-token") str)))

(defn- fail! [message]
  (binding [*out* *err*]
    (println message))
  (System/exit 2))

(defn- refresh-titles!
  "Updates the stored 1Password titles of every credential from Connect."
  [{:keys [store connect]}]
  (try
    (store/write! store {:command :credential/titles
                         :titles  (connect/titles connect (store/read store store/credentials))})
    (catch Exception e
      (binding [*out* *err*]
        (println "ts-broker: title refresh failed:" (ex-message e))))))

(defn- stop-titles! [^ScheduledThreadPoolExecutor titles wait-ms failures]
  (when titles
    (.shutdownNow titles)
    (try
      (when-not (.awaitTermination titles wait-ms TimeUnit/MILLISECONDS)
        (swap! failures conj {:component :titles :type ::listener/drain-timeout}))
      (catch InterruptedException _
        (.interrupt (Thread/currentThread))
        (swap! failures conj {:component :titles :type ::listener/drain-timeout :interrupted? true})))))

(defn stop!
  "Stops `system`, draining HTTP, background title refreshes, opted-in
  connector subsystems, and the decide socket before closing the store.
  Idempotent once drained.

  Throws `ex-info` with `:type :ts-broker.listener/drain-timeout` and
  leaves the store open when any component still has active work, so
  callers can retry [[stop!]] once blocked handlers exit."
  ([system] (stop! system nil))
  ([{:keys [store socket http connectors ^ScheduledThreadPoolExecutor titles store-stopped]} opts]
   (let [wait-ms (long (or (:stop-timeout-ms opts) 5000))
         failures (atom [])]
     (when-let [coord (:coordinator connectors)]
       (coordinator/begin-stop! coord))
     (stop-titles! titles wait-ms failures)
     (when http
       (try
         (http/stop! http)
         (catch Exception e
           (swap! failures conj {:component :http :type (or (:type (ex-data e)) ::stop-failed)}))))
     (when connectors
       (try
         (runtime/stop! connectors opts)
         (catch clojure.lang.ExceptionInfo e
           (if (= ::listener/drain-timeout (:type (ex-data e)))
             (swap! failures into (:failures (ex-data e)))
             (swap! failures conj {:component :connectors :type (or (:type (ex-data e)) ::stop-failed)})))
         (catch Exception _
           (swap! failures conj {:component :connectors :type ::stop-failed}))))
     (when socket
       (try
         (if opts
           (listener/stop! socket opts)
           (socket/stop! socket))
         (catch Exception e
           (swap! failures conj {:component :decide
                                 :type      (or (:type (ex-data e)) ::stop-failed)
                                 :state     (ex-data e)}))))
     (when (seq @failures)
       (throw (ex-info (str "ts-broker: stop incomplete, store left open: "
                            (str/join ", " (map (comp name :component) @failures)))
                       {:type     ::listener/drain-timeout
                        :failures @failures})))
     (when (and store (or (nil? store-stopped) (compare-and-set! store-stopped false true)))
       (store/stop! store))
     nil)))

(defn start!
  "Starts the store, any opted-in ward connector runtime, the decide
  socket, and the UI from parsed `opts`. With a Connect URL it also
  refreshes the credentials' 1Password titles at start and every 10
  minutes. Cleans up any partially started components if a required
  component fails to start. Returns the running system for [[stop!]]."
  [opts]
  (let [members (some-> (:members opts) slurp http/parse-members)
        connect-url (:connect-url opts)
        connect-token-path (when connect-url (token-file opts))
        token (some-> connect-token-path slurp str/trim)
        clock (or (:clock opts) #(Instant/now))
        store-opts (cond-> {:clock clock}
                     (:audit-out opts) (assoc :audit-out (:audit-out opts)))
        reserved-sockets (into #{} (keep runtime/canonical-path)
                               [(:socket opts)
                                (:ui-socket opts)
                                (:db opts)
                                (some-> (:db opts) (str "-wal"))
                                (some-> (:db opts) (str "-shm"))])
        reserved-credentials (into #{} (keep runtime/canonical-path) [connect-token-path])
        st (store/start! (:db opts) store-opts)
        store-stopped (atom false)
        partial (atom {:store st :store-stopped store-stopped})]
    (try
      (let [connectors (runtime/start! st (assoc (select-keys opts connector-opt-keys)
                                                 :clock                     clock
                                                 :definitions               (or (:definitions members) #{})
                                                 :reserved-sockets          reserved-sockets
                                                 :reserved-credential-files reserved-credentials))
            _ (swap! partial assoc :connectors connectors)
            ctx (cond-> {:store      st
                         :clock      clock
                         :connect    (some-> connect-url (connect/client token {:proxy-socket (:connect-proxy opts)}))
                         :connectors (runtime/handoff connectors)}
                  (accounts/valid-origin? (:google-origin opts))
                  (assoc :google-origin (:google-origin opts)))
            sock (socket/start! st (:socket opts) {})
            _ (swap! partial assoc :socket sock)
            http-srv (http/start! (merge (lib/routes 'ts-broker.accounts 'ts-broker.pages 'ts-broker.actions)
                                         {:socket      (:ui-socket opts)
                                          :ctx         ctx
                                          :css         (str pages/css "\n" picker/css)
                                          :datastar-js (or (:datastar-js opts) (datastar-js))
                                          :members     members}))
            _ (swap! partial assoc :http http-srv)
            titles (when (:connect ctx)
                     (doto (ScheduledThreadPoolExecutor. 1)
                       (.scheduleWithFixedDelay #(refresh-titles! ctx) 0 10 TimeUnit/MINUTES)))
            _ (swap! partial assoc :titles titles)]
        {:store         st
         :store-stopped store-stopped
         :titles        titles
         :socket        sock
         :http          http-srv
         :connectors    connectors})
      (catch Throwable t
        (try (stop! @partial) (catch Exception _ nil))
        (throw t)))))

(defn- format-connector-status [status]
  (str/join ", "
            (for [k [:google :connector :setup :discovery :authorize]
                  :let [{:keys [state reason]} (get status k)]
                  :when (not= :disabled state)]
              (if reason
                (str (name k) "=" (name state) "(" (name reason) ")")
                (str (name k) "=" (name state))))))

(def ^:private valid-boolean-strings #{"true" "false"})

(defn- cli-error! [cause message]
  (throw (ex-info message {:type :org.babashka/cli :cause cause})))

(defn- validate-raw-cli-args! [args cli-spec]
  (let [v (vec args)
        n (count v)]
    (loop [i 0]
      (when (< i n)
        (let [tok (nth v i)]
          (cond
            (= "--" tok)
            (cli-error! :unexpected-args "Unexpected argument: --")

            (str/starts-with? tok "--")
            (let [eq-idx (str/index-of tok "=")
                  flag (if eq-idx (subs tok 0 eq-idx) tok)
                  opt-key (keyword (subs flag 2))
                  opt-spec (get cli-spec opt-key)
                  coerce (:coerce opt-spec)]
              (cond
                (= :boolean coerce)
                (if eq-idx
                  (let [val-str (subs tok (inc eq-idx))]
                    (cond
                      (str/blank? val-str)
                      (cli-error! :coerce (str "Missing value for option " flag))

                      (not (contains? valid-boolean-strings val-str))
                      (cli-error! :coerce (str "Invalid boolean value for " flag ": " (pr-str val-str) " (expected true or false)"))

                      :else (recur (inc i))))
                  (let [nxt (when (< (inc i) n) (nth v (inc i)))]
                    (cond
                      (or (nil? nxt) (str/starts-with? nxt "-"))
                      (recur (inc i))

                      (contains? valid-boolean-strings nxt)
                      (recur (+ i 2))

                      (str/blank? nxt)
                      (cli-error! :coerce (str "Missing value for option " flag))

                      :else
                      (cli-error! :coerce (str "Invalid boolean value for " flag ": " (pr-str nxt) " (expected true or false)")))))

                (= :string coerce)
                (if eq-idx
                  (let [val-str (subs tok (inc eq-idx))]
                    (if (str/blank? val-str)
                      (cli-error! :coerce (str "Missing value for option " flag))
                      (recur (inc i))))
                  (let [nxt (when (< (inc i) n) (nth v (inc i)))]
                    (if (or (nil? nxt) (str/blank? nxt) (str/starts-with? nxt "-"))
                      (cli-error! :coerce (str "Missing value for option " flag))
                      (recur (+ i 2)))))

                :else (recur (inc i))))

            :else (recur (inc i))))))))

(defn parse-opts
  "Parses CLI option arguments against `cli-spec`, rejecting unknown
  options, missing or blank option values, unrecognized boolean values
  (only `true` and `false` are accepted), and unexpected positional
  arguments. Throws `ex-info` with `:type :org.babashka/cli` on error."
  [args cli-spec]
  (validate-raw-cli-args! args cli-spec)
  (let [{:keys [opts] remaining :args} (cli/parse-args args {:spec cli-spec :restrict (keys cli-spec)})]
    (when (seq remaining)
      (cli-error! :unexpected-args (str "Unexpected argument: " (pr-str (first remaining)))))
    opts))

(defn- parse-cli [args cli-spec]
  (try
    (parse-opts args cli-spec)
    (catch clojure.lang.ExceptionInfo e
      (if (= :org.babashka/cli (:type (ex-data e)))
        (fail! (str "ts-broker: " (ex-message e)))
        (throw e)))))

(def ^:private default-shutdown-step-ms 5000)
(def ^:private default-shutdown-retry-delay-ms 250)
(def ^:private default-shutdown-log-interval-ms 10000)

(def ^:private drain-timeout-types
  #{::listener/drain-timeout ::coordinator/drain-timeout})

(defn- log-shutdown! [& parts]
  (binding [*out* *err*]
    (apply println parts)))

(defn- drain-timeout-ex? [ex]
  (let [{:keys [type failures]} (ex-data ex)]
    (and (= ::listener/drain-timeout type)
         (boolean (some #(contains? drain-timeout-types (:type %)) failures)))))

(defn- interrupted-drain? [ex]
  (or (.isInterrupted (Thread/currentThread))
      (boolean (some #(or (:interrupted? %) (get-in % [:state :interrupted?]))
                     (:failures (ex-data ex))))))

(defn- waiting-components [ex]
  (str/join ", " (distinct (map (comp name :component) (:failures (ex-data ex))))))

(defn shutdown!
  "Drains `system` for process shutdown, such as `SIGTERM`.

  Each [[stop!]] attempt receives `:stop-timeout-ms` as a per-component
  drain budget. Because [[stop!]] drains components sequentially, one
  attempt may take longer than that budget. `shutdown!` retries across
  drain-timeout failures with no aggregate retry cutoff until active
  work, including in-flight rotating refreshes, finishes and the store
  closes. External kill limits, such as systemd `TimeoutStopSec`, are
  separate and bound total stop time.

  Returns `true` when drained cleanly, or `false` without closing the
  store when the shutdown thread is interrupted or an unexpected
  non-drain stop error occurs.

  Options:

  | key                | description |
  |--------------------|-------------|
  | `:stop-timeout-ms` | Per-component drain budget passed to each [[stop!]] attempt, in milliseconds (default `5000`) |
  | `:retry-delay-ms`  | Pause between drain retries, in milliseconds (default `250`) |
  | `:log-interval-ms` | Minimum interval between stderr waiting logs, in milliseconds (default `10000`) |"
  ([system] (shutdown! system nil))
  ([system {:keys [stop-timeout-ms retry-delay-ms log-interval-ms]}]
   (let [step-ms (max 1 (long (or stop-timeout-ms default-shutdown-step-ms)))
         delay-ms (max 1 (long (or retry-delay-ms default-shutdown-retry-delay-ms)))
         log-interval-ns (* (max 1 (long (or log-interval-ms default-shutdown-log-interval-ms))) 1000000)]
     (loop [last-log-ns nil]
       (let [res (try
                   (stop! system {:stop-timeout-ms step-ms})
                   :drained
                   (catch clojure.lang.ExceptionInfo e
                     (if (drain-timeout-ex? e)
                       {:timeout e}
                       {:error e}))
                   (catch Exception e
                     {:error e}))]
         (cond
           (= :drained res) true

           (:timeout res)
           (let [ex (:timeout res)]
             (if (interrupted-drain? ex)
               (do (log-shutdown! "ts-broker: shutdown incomplete:" (ex-message ex))
                   false)
               (let [now-ns (System/nanoTime)
                     next-log-ns (if (or (nil? last-log-ns)
                                         (>= (- now-ns (long last-log-ns)) log-interval-ns))
                                   (do (log-shutdown! "ts-broker: shutdown waiting for active work to drain (store kept open):"
                                                      (waiting-components ex))
                                       now-ns)
                                   last-log-ns)]
                 (try
                   (Thread/sleep delay-ms)
                   (catch InterruptedException _
                     (.interrupt (Thread/currentThread))))
                 (if (.isInterrupted (Thread/currentThread))
                   (do (log-shutdown! "ts-broker: shutdown incomplete:" (ex-message ex))
                       false)
                   (recur next-log-ns)))))

           :else
           (do (log-shutdown! "ts-broker: shutdown incomplete:" (ex-message (:error res)))
               false)))))))

(defn -main [& args]
  (let [[command & more] args]
    (case command
      "serve" (let [opts (parse-cli more spec)]
                (when (and (:connect-url opts) (not (some-> (token-file opts) fs/exists?)))
                  (fail! "ts-broker: --connect-url needs a token file or the op-connect-token credential."))
                (let [system (try
                               (start! opts)
                               (catch clojure.lang.ExceptionInfo e
                                 (if (#{::store/schema ::http/members
                                        ::listener/unsafe-socket-path ::listener/socket-in-use}
                                      (:type (ex-data e)))
                                   (fail! (str "ts-broker: " (ex-message e)))
                                   (throw e))))]
                  (binding [*out* *err*]
                    (println "ts-broker: decide on" (:socket opts) "and UI on" (:ui-socket opts))
                    (when (get-in system [:connectors :enabled?])
                      (println "ts-broker: connectors" (format-connector-status (get-in system [:connectors :status])))))
                  (.addShutdownHook (Runtime/getRuntime)
                                    (Thread. #(shutdown! system)))
                  @(promise)))
      "downgrade" (let [{:keys [db]} (parse-cli more (select-keys spec [:db]))]
                    (try
                      (store/downgrade! db)
                      (binding [*out* *err*]
                        (println "ts-broker: downgraded" db "to the previous release's schema."))
                      (catch clojure.lang.ExceptionInfo e
                        (if (#{::store/schema ::store/downgrade} (:type (ex-data e)))
                          (fail! (str "ts-broker: " (ex-message e)))
                          (throw e)))))
      ("help" "--help" "-h" nil) (print usage)
      (fail! (str "ts-broker: unknown command " (pr-str command) "\n\n" usage)))))

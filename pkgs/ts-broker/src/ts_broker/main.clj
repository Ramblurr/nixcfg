(ns ts-broker.main
  "Command line entry point of ts-broker."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [babashka.http-client :as http-client]
   [clojure.string :as str]
   [ts-broker.accounts]
   [ts-broker.actions]
   [ts-broker.connect :as connect]
   [ts-broker.connections]
   [ts-broker.http :as http]
   [ts-broker.lib :as lib]
   [ts-broker.listener :as listener]
   [ts-broker.pages :as pages]
   [ts-broker.runtime :as runtime]
   [ts-broker.socket :as socket]
   [ts-broker.store :as store])
  (:import
   [java.time Instant]
   [java.util.concurrent ScheduledThreadPoolExecutor TimeUnit]))

(def spec
  {:db                   {:desc    "SQLite database file"
                          :default "/var/lib/ts-broker/broker.db"}
   :socket               {:desc    "Unix socket for decide requests"
                          :default "/run/ts-broker/decide.sock"}
   :ui-socket            {:desc    "Unix socket of the UI, for ts-plug"
                          :default "/run/ts-broker/ui/ui.sock"}
   :members              {:desc "JSON file of the member table: Tailscale logins to member IDs, and admins. Without it no one reaches the UI"}
   :connect-url          {:desc "1Password Connect URL for the catalog"}
   :connect-proxy        {:desc "Unix socket of the HTTP proxy that Connect requests go through"}
   :connect-token-file   {:desc "File with the Connect token (default: the op-connect-token systemd credential)"}
   :connector-socket     {:desc "Optional unix socket for household Swamp read-only connector queries (off by default)"}
   :connector-peer-user  {:desc    "Exact unix peer user for --connector-socket"
                          :default runtime/default-connector-peer}
   :setup-socket         {:desc "Optional unix socket for household Swamp calendar discovery reports (off by default)"}
   :setup-peer-user      {:desc    "Exact unix peer user for --setup-socket"
                          :default runtime/default-setup-peer}
   :authorize-socket     {:desc "Optional unix socket for ts-egress Calendar authorization requests (off by default)"}
   :authorize-peer-user  {:desc    "Exact unix peer user for --authorize-socket"
                          :default runtime/default-authorize-peer}
   :google-origin        {:desc "Optional HTTPS origin of the broker for Google OAuth callbacks (off by default)"}
   :google-client-file   {:desc "Optional canonical Google Web OAuth client JSON file (off by default)"}
   :google-consent       {:desc    "Allow starting Google consent flows when Google OAuth is configured"
                          :coerce  :boolean
                          :default false}
   :swamp-url            {:desc "Optional loopback household Swamp base URL (http://127.0.0.1:<port>) for setup discovery"}
   :discovery-token-file {:desc "Optional separate credential file with the user:ts-broker-setup bearer token"}})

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
        reserved-sockets (into #{} (keep runtime/canonical-path) [(:socket opts) (:ui-socket opts)])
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
            ctx {:store      st
                 :clock      clock
                 :connect    (some-> connect-url (connect/client token {:proxy-socket (:connect-proxy opts)}))
                 :connectors (runtime/handoff connectors)}
            sock (socket/start! st (:socket opts) {})
            _ (swap! partial assoc :socket sock)
            http-srv (http/start! (merge (lib/routes 'ts-broker.accounts 'ts-broker.pages 'ts-broker.actions)
                                         {:socket      (:ui-socket opts)
                                          :ctx         ctx
                                          :css         pages/css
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

(defn- parse-cli [args cli-spec]
  (try
    (cli/parse-opts args {:spec cli-spec :restrict (keys cli-spec)})
    (catch clojure.lang.ExceptionInfo e
      (if (= :org.babashka/cli (:type (ex-data e)))
        (fail! (str "ts-broker: " (ex-message e)))
        (throw e)))))

(defn -main [& args]
  (let [[command & more] args]
    (case command
      "serve" (let [opts (parse-cli more spec)]
                (when (and (:connect-url opts) (not (some-> (token-file opts) fs/exists?)))
                  (fail! "ts-broker: --connect-url needs a token file or the op-connect-token credential."))
                (let [system (try
                               (start! opts)
                               (catch clojure.lang.ExceptionInfo e
                                 (if (#{::store/schema ::http/members} (:type (ex-data e)))
                                   (fail! (str "ts-broker: " (ex-message e)))
                                   (throw e))))]
                  (binding [*out* *err*]
                    (println "ts-broker: decide on" (:socket opts) "and UI on" (:ui-socket opts))
                    (when (get-in system [:connectors :enabled?])
                      (println "ts-broker: connectors" (format-connector-status (get-in system [:connectors :status])))))
                  (.addShutdownHook (Runtime/getRuntime)
                                    (Thread. #(try
                                                (stop! system)
                                                (catch Exception e
                                                  (binding [*out* *err*]
                                                    (println "ts-broker: shutdown incomplete:" (ex-message e)))))))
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

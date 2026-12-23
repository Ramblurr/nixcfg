(ns ts-broker.connectors
  "Authenticated connector discovery for `connectors-discovery/1`
  (`GET /api/v1/connectors`).

  Builds and validates the discovery document from the broker's SQLite
  store and the runtime handoff in `(:connectors ctx)`. Makes no provider
  calls and performs no writes. Fails closed with `503 unavailable` when
  the store, runtime handoff, body size, or contract checks fail.

  Future browser account pages under `/`, `/accounts`, and
  `/accounts/google` can reuse [[google-configured?]],
  [[google-calendar]], and [[connector-state]] so the web UI and
  discovery API share one source of truth."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [ts-broker.connections :as connections]
   [ts-broker.google :as google]
   [ts-broker.store :as store])
  (:import
   [java.nio.charset StandardCharsets]
   [java.time Duration]))

(def api-path
  "HTTP path of the authenticated connector discovery endpoint."
  "/api/v1/connectors")

(def max-body-bytes
  "Maximum UTF-8 byte length of a discovery response body."
  65536)

(def default-read-wait
  "Longest wait for a store reader connection."
  (Duration/ofSeconds 2))

(def google-calendar
  "Static metadata for the Google Calendar connector."
  {:key         "google_calendar"
   :provider    "google"
   :capability  "calendar"
   :name        "Google Calendar"
   :description "Read and edit selected calendars"
   :path        "/accounts/google"})

(def ^:private member-re #"[a-z][a-z0-9-]{0,31}")
(def ^:private key-re #"[a-z][a-z0-9_]{0,31}")
(def ^:private path-re #"/accounts(/[a-z0-9][a-z0-9_-]*){1,7}")
(def ^:private control-re #"[\x{0}-\x{1f}\x{7f}-\x{9f}\x{202a}-\x{202e}\x{2066}-\x{2069}]")

(def ^:private connector-states
  #{"available" "connected" "reconnect_required" "disabled"})

(def ^:private account-states
  #{"connected" "reconnect_required" "disabled"})

(def ^:private forbidden-keys
  #{"token" "access_token" "refresh_token" "id_token" "client_secret" "code"
    "url" "href" "email" "sub"})

(defn- matches? [re s]
  (and (string? s) (some? (re-matches re s))))

(defn- text? [s lo hi]
  (and (string? s)
       (<= lo (count s) hi)
       (not (re-find control-re s))))

(defn- distinct-values? [xs]
  (or (empty? xs) (apply distinct? xs)))

(defn- key-names [x]
  (cond
    (map? x) (concat (map name (keys x)) (mapcat key-names (vals x)))
    (sequential? x) (mapcat key-names x)
    :else nil))

(defn connector-state
  "Returns the derived connector state implied by `accounts`: `available`
  when empty, `connected` when any account is connected,
  `reconnect_required` when none is connected and any needs reconnecting,
  else `disabled`."
  [accounts]
  (let [states (set (map :state accounts))]
    (cond
      (empty? accounts) "available"
      (states "connected") "connected"
      (states "reconnect_required") "reconnect_required"
      :else "disabled")))

(defn- account-error [{:keys [accountId label state]}]
  (cond
    (not (google/id? "acct_" accountId)) "account_id"
    (some? (google/label-error label)) "label"
    (not (account-states state)) "account_state"))

(defn- connector-error [{:keys [key provider capability name description state path accounts]}]
  (or (cond
        (not (matches? key-re key)) "key"
        (not (matches? key-re provider)) "provider"
        (not (matches? key-re capability)) "capability"
        (not (text? name 1 64)) "name"
        (not (text? description 0 256)) "description"
        (not (and (matches? path-re path) (<= (count path) 128))) "path"
        (not (and (sequential? accounts) (every? map? accounts) (<= (count accounts) 32))) "accounts")
      (some account-error accounts)
      (cond
        (not (distinct-values? (map :accountId accounts))) "duplicate_account"
        (not (connector-states state)) "state"
        (not= state (connector-state accounts)) "state_mismatch")))

(defn validate-document
  "Validates a parsed `connectors-discovery/1` document `doc`.

  Returns `{:valid false :error code}` on a document-level failure, or
  `{:valid true :connectorErrors {key-kw code}}` with an entry for each
  connector that fails its own rules."
  [doc]
  (let [connectors (:connectors doc)]
    (cond
      (not (map? doc)) {:valid false :error "malformed"}
      (some (comp forbidden-keys str/lower-case) (key-names doc)) {:valid false :error "forbidden_key"}
      (not= 1 (:version doc)) {:valid false :error "version"}
      (not (matches? member-re (:member doc))) {:valid false :error "member"}
      (not (and (sequential? connectors) (every? map? connectors) (<= (count connectors) 32)))
      {:valid false :error "connectors"}
      (not (distinct-values? (map :key connectors))) {:valid false :error "duplicate_connector"}
      :else {:valid           true
             :connectorErrors (into {}
                                    (keep (fn [c]
                                            (when-let [e (connector-error c)]
                                              [(keyword (str (:key c))) e])))
                                    connectors)})))

(defn google-configured?
  "Returns true when `ctx` carries an enabled, configured Google
  connector handoff from [[ts-broker.runtime/handoff]]. Returns false
  when connectors are absent or Google is not configured, and throws
  `:ts-broker.connectors/config` when `:connectors` is malformed or
  inconsistent."
  [ctx]
  (let [handoff (:connectors ctx)]
    (cond
      (nil? handoff) false
      (not (map? handoff))
      (throw (ex-info "Invalid connectors handoff." {:type ::config}))
      (and (true? (:google-configured? handoff))
           (not (true? (:enabled? handoff))))
      (throw (ex-info "Inconsistent connectors handoff." {:type ::config}))
      (and (true? (:google-configured? handoff))
           (contains? handoff :status)
           (not= :running (get-in handoff [:status :google :state])))
      (throw (ex-info "Inconsistent Google status in connectors handoff." {:type ::config}))
      :else (and (true? (:enabled? handoff))
                 (true? (:google-configured? handoff))))))

(defn document
  "Returns the `connectors-discovery/1` response map for `member`.
  Omits the Google Calendar connector when `google-configured?` is false."
  [member google-configured? accounts]
  (let [entries (mapv (fn [{:keys [account-id label state]}]
                        {:accountId account-id
                         :label     label
                         :state     state})
                      accounts)]
    {:version    1
     :member     member
     :connectors (if google-configured?
                   [(assoc google-calendar
                           :state (connector-state entries)
                           :accounts entries)]
                   [])}))

(def ^:private json-headers
  {"Content-Type"  "application/json"
   "Cache-Control" "no-store"})

(defn error-response
  "Returns a `no-store` JSON error response for `/api/v1/connectors`."
  [status error-code]
  {:status  status
   :headers json-headers
   :body    (json/generate-string {:version 1 :error error-code})})

(defn- log-unavailable! [stage reason]
  (binding [*out* *err*]
    (println (str "ts-broker: connectors discovery unavailable (" stage ": " reason ")"))))

(defn response
  "Returns the Ring response for `GET /api/v1/connectors` for
  authenticated `member`. Reads only from `(:store ctx)` and the runtime
  handoff in `(:connectors ctx)` with no provider calls. Fails closed
  with `503 unavailable` on store, handoff, size, or contract validation
  failures."
  [ctx member]
  (try
    (let [store (:store ctx)
          read-wait (or (:connectors-read-wait ctx) default-read-wait)]
      (when-not store
        (throw (ex-info "Store is missing from context." {:type ::unavailable})))
      (let [configured? (google-configured? ctx)
            accounts (if configured?
                       (store/read store read-wait #(connections/member-accounts % member))
                       [])
            doc (document member configured? accounts)
            checked (validate-document doc)
            body (json/generate-string doc)
            size (alength (.getBytes body StandardCharsets/UTF_8))]
        (if (and (= {:valid true :connectorErrors {}} checked)
                 (<= size max-body-bytes))
          {:status  200
           :headers json-headers
           :body    body}
          (do (log-unavailable! "contract" (or (:error checked)
                                               (when (seq (:connectorErrors checked)) "connector")
                                               "too_large"))
              (error-response 503 "unavailable")))))
    (catch Exception e
      (log-unavailable! "read" (or (some-> (ex-data e) :type name)
                                   (.getSimpleName (class e))))
      (error-response 503 "unavailable"))))

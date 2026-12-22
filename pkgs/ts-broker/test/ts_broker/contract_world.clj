(ns ts-broker.contract-world
  "The frozen contract fixtures of the ward connectors work item, and their
  world as rows of a broker database."
  (:require
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [ts-broker.connections :as connections]
   [ts-broker.google :as google]))

(def issuer "https://accounts.google.com")
(def client "client-1.apps.googleusercontent.com")

(defn fixture
  "Returns the cases of fixture `suite`, such as `oauth-callback`."
  [suite]
  (json/parse-string (slurp (io/resource (str "ts_broker/fixtures/" suite ".json"))) true))

(def world (fixture "world"))

(defn member-of
  "Returns the member ID of tailnet `login`."
  [login]
  (get (:logins world) (keyword login)))

(defn seed!
  "Writes `w`'s connections, links, selections and pending revocations into
  the database at `path`, with each credential handle as the stored
  refresh token. A calendar's Google ID comes from `w`'s `:calendars`,
  else it is `google-` and the calendar ID."
  [path {:keys [connections links pendingRevocations calendars]}]
  (let [db (sq/open path)
        ids (into {}
                  (for [[sub {:keys [credentialHandle scopes working]}] connections]
                    [(name sub)
                     (:last-insert-rowid
                      (sq/execute! db ["insert into google_connection
                                          (issuer, client_id, subject, refresh_token, scopes, working, generation, created, updated)
                                        values (?, ?, ?, ?, ?, ?, 1, 'seed', 'seed')"
                                       issuer client (name sub) (or credentialHandle (str "handle-" (name sub)))
                                       (json/generate-string scopes) (if working 1 0)]))]))]
    (doseq [[id {:keys [member sub label state ceiling revision selections]}] links]
      (sq/execute! db ["insert into google_link (account_id, member, connection, label, ceiling, state, revision, created, updated)
                        values (?, ?, ?, ?, ?, ?, ?, 'seed', 'seed')"
                       (name id) member (ids sub) label ceiling state (or revision "r0")])
      (doseq [{:keys [calendarId access accessRole] calendar-name :name} selections]
        (sq/execute! db ["insert into google_calendar (calendar_id, account_id, google_id) values (?, ?, ?)"
                         calendarId (name id) (get calendars (keyword calendarId) (str "google-" calendarId))])
        (sq/execute! db ["insert into google_selection (calendar_id, name, access_role, access) values (?, ?, ?, ?)"
                         calendarId calendar-name accessRole access])))
    (doseq [[ref {:keys [member sub credentialHandle]}] pendingRevocations]
      (sq/execute! db ["insert into google_revocation
                          (retry_ref, member, issuer, client_id, subject, refresh_token, label, attempts, created, updated)
                        values (?, ?, ?, ?, ?, ?, null, 0, 'seed', 'seed')"
                       (name ref) member issuer client sub (or credentialHandle (str "handle-" sub))]))
    (sq/close! db)))

(defn callback-world
  "Returns the world with an `oauth-callback` case's stored connections and
  pending revocations laid over it."
  [{:keys [connections pendingRevocations]}]
  (reduce (fn [w {:keys [sub scopes working links]}]
            (reduce (fn [w {:keys [accountId member]}]
                      (update-in w [:links (keyword accountId)]
                                 #(or % {:member member :sub sub :label nil
                                         :state (if working "ok" "reconnect_required")
                                         :ceiling (or (google/scope-ceiling scopes) "read")
                                         :selections []})))
                    (assoc-in w [:connections (keyword sub)] {:scopes scopes :working working})
                    links))
          (update world :pendingRevocations merge pendingRevocations)
          connections))

(defn- socket-answer [read {:keys [op member accountId]}]
  (case op
    "accounts" {:v 1 :ok true
                :accounts (mapv (fn [{:keys [account-id label state]}]
                                  {:accountId account-id :label label :state state})
                                (read connections/member-accounts member))}
    "calendars" (let [{:keys [error calendars]} (read connections/calendars member accountId)]
                  (if error
                    {:v 1 :ok false :error error}
                    {:v 1 :ok true :accountId accountId
                     :calendars (mapv (fn [c] {:calendarId (:calendar-id c) :name (:name c) :access (:access c)})
                                      calendars)}))))

(defn read-step
  "Answers a `discovery`, `socket` or `route` step of a `disconnect` case
  from store reads. `read` calls a query with a reader connection and
  arguments. `retry-ref` is the minted reference the step's `retryRef`
  stands for."
  [read retry-ref {:keys [step login request method path]}]
  (let [member (member-of login)]
    (case step
      "discovery" {:accounts (mapv :account-id (read connections/member-accounts member))}
      "socket" (socket-answer read request)
      "route" (if (if (= "GET" method)
                    (read connections/account member (last (str/split path #"/")))
                    (read connections/revocation-credential member retry-ref))
                {:status 200}
                {:status 404 :reason "not_found"}))))

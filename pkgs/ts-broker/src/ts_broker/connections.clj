(ns ts-broker.connections
  "Durable Google connections, member links, calendar selections and
  pending revocations, as write commands of [[ts-broker.store/command]] and
  read queries on a reader connection.

  A connection is one stored refresh credential per (issuer, OAuth client,
  verified subject). A member link joins one member to one connection under
  an opaque account ID. The last link's disconnect moves the credential
  into a pending revocation record, owned by the disconnecting member, that
  blocks consent for its subject until the owner's retry finishes.

  No command stores an access token. Results, errors and audit rows hold
  only opaque IDs: never a token, subject, email, Google calendar ID or
  calendar name. Commands from the network compare and set on the
  connection's `generation`, so a stale refresh never touches a later
  credential. A rotation of a credential that a disconnect moved into a
  pending revocation replaces the record's credential, so the revocation
  presents the successor. A revocation's answer finishes the record only
  while the record still holds the credential that was presented."
  (:require
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [ts-broker.google :as google]
   [ts-broker.store :as store]))

(defn- query [db sql & args]
  (sq/query db (into [sql] args)))

(defn- connection-row [row]
  (when row
    {:id         (:id row)
     :scopes     (json/parse-string (:scopes row))
     :working    (= 1 (:working row))
     :generation (:generation row)}))

(defn- connection [db {:keys [issuer client-id subject]}]
  (connection-row
   (first (query db "select * from google_connection where issuer = ? and client_id = ? and subject = ?"
                 issuer client-id subject))))

(defn- member-link
  "Returns `member`'s link `account-id` with its connection's credential
  state, or nil when the link does not exist or is another member's."
  [db member account-id]
  (when-let [row (first (query db "select l.*, c.scopes, c.working
                                   from google_link l join google_connection c on c.id = l.connection
                                   where l.account_id = ? and l.member = ?"
                               account-id member))]
    {:account-id (:account_id row)
     :connection (:connection row)
     :label      (:label row)
     :ceiling    (:ceiling row)
     :state      (:state row)
     :revision   (:revision row)
     :credential {:scopes (json/parse-string (:scopes row)) :working (= 1 (:working row))}}))

(defn- audit!
  "Appends an `account` audit row. `actor` and `member` are nil for the
  broker's own credential events."
  [tx actor member action detail]
  (store/audit! tx {:kind   "account"
                    :actor  actor
                    :detail (merge (cond-> {:action action} member (assoc :member member)) detail)}))

(defn- now [tx]
  (str ((:clock tx))))

(defn- revision []
  (str (random-uuid)))

(defn- refuse!
  "Throws for a command that no caller may send. The message names the
  command only."
  [command]
  (throw (ex-info (str "Malformed " (name command) " command.") {:type ::malformed})))

(defn- text? [s]
  (and (string? s) (not (str/blank? s))))

;; Consent

(defn- consent-ok? [{:keys [actor member intent account-id issuer client-id subject scopes refresh-token]}]
  (and (text? actor) (text? member) (text? issuer) (text? client-id) (text? subject)
       (or (= "add" intent) (and (= "reconnect" intent) (text? account-id)))
       (sequential? scopes) (every? string? scopes)
       (or (nil? refresh-token) (text? refresh-token))))

(defn- pending? [db {:keys [issuer client-id subject]}]
  (seq (query db "select 1 from google_revocation where issuer = ? and client_id = ? and subject = ?"
              issuer client-id subject)))

(defn- own-link [db member conn]
  (when conn
    (:account_id (first (query db "select account_id from google_link where member = ? and connection = ?"
                               member (:id conn))))))

(defn- store-credential!
  "Applies `change` to the subject's stored credential and returns the
  connection ID."
  [tx {:keys [issuer client-id subject scopes refresh-token]} conn change]
  (let [db (:conn tx)
        at (now tx)]
    (case change
      "created" (:last-insert-rowid
                 (sq/execute! db ["insert into google_connection
                                     (issuer, client_id, subject, refresh_token, scopes, working, generation, created, updated)
                                   values (?, ?, ?, ?, ?, 1, 1, ?, ?)"
                                  issuer client-id subject refresh-token (json/generate-string scopes) at at]))
      "replaced" (do (sq/execute! db ["update google_connection
                                       set refresh_token = ?, scopes = ?, working = 1, generation = generation + 1, updated = ?
                                       where id = ?"
                                      refresh-token (json/generate-string scopes) at (:id conn)])
                     (:id conn))
      "kept" (:id conn))))

(defmethod store/command :google/consent
  [tx {:keys [actor member intent account-id scopes refresh-token] :as cmd}]
  (when-not (consent-ok? cmd)
    (refuse! :google/consent))
  (let [db (:conn tx)
        conn (connection db cmd)
        target (when (= "reconnect" intent) (member-link db member account-id))
        decision (google/consent {:intent         intent
                                  :scopes         scopes
                                  :refresh-token? (some? refresh-token)
                                  :pending?       (pending? db cmd)
                                  :target         (when target {:same-subject? (= (:connection target) (:id conn))})
                                  :connection     conn
                                  :own-link       (own-link db member conn)})
        {:keys [outcome credential ceiling]} decision
        result (case outcome
                 "linked"
                 (let [id (store-credential! tx cmd conn credential)
                       new-id (google/mint-id "acct_")
                       at (now tx)]
                   (sq/execute! db ["insert into google_link
                                       (account_id, member, connection, label, ceiling, state, revision, created, updated)
                                     values (?, ?, ?, null, ?, 'ok', ?, ?, ?)"
                                    new-id member id ceiling (revision) at at])
                   (assoc decision :account-id new-id))

                 "reconnected"
                 (do (store-credential! tx cmd conn credential)
                     (sq/execute! db ["update google_link set ceiling = ?, state = 'ok', revision = ?, updated = ?
                                       where account_id = ?"
                                      ceiling (revision) (now tx) account-id])
                     (assoc decision :account-id account-id))

                 decision)]
    (audit! tx actor member "consent"
            (cond-> {:intent intent :outcome outcome}
              (:account-id result) (assoc :accountId (:account-id result))
              credential (assoc :credential credential :ceiling ceiling)))
    result))

;; Disconnect and pending revocation

(defmethod store/command :google/disconnect
  [tx {:keys [actor member account-id confirm]}]
  (let [db (:conn tx)
        link (member-link db member account-id)
        result (cond
                 (nil? link) {:outcome "not_found"}
                 (not= confirm account-id) {:outcome "confirmation_required"}
                 :else
                 (let [conn-id (:connection link)]
                   (sq/execute! db ["delete from google_link where account_id = ?" account-id])
                   (if (seq (query db "select 1 from google_link where connection = ?" conn-id))
                     {:outcome "kept_for_others"}
                     (let [retry-ref (google/mint-id "rvk_")
                           at (now tx)]
                       (sq/execute! db ["insert into google_revocation
                                           (retry_ref, member, issuer, client_id, subject, refresh_token, label, attempts, created, updated)
                                         select ?, ?, issuer, client_id, subject, refresh_token, ?, 0, ?, ?
                                         from google_connection where id = ?"
                                        retry-ref member (:label link) at at conn-id])
                       (sq/execute! db ["delete from google_connection where id = ?" conn-id])
                       {:outcome "revoking" :retry-ref retry-ref}))))]
    (audit! tx actor member "disconnect"
            (cond-> {:outcome (:outcome result) :accountId account-id}
              (:retry-ref result) (assoc :retryRef (:retry-ref result))))
    result))

(def ^:private upstream-outcomes #{"ok" "invalid_grant" "transient"})

(defmethod store/command :google/revocation-finished
  [tx {:keys [actor member retry-ref upstream presented]}]
  (when-not (and (upstream-outcomes upstream) (text? presented))
    (refuse! :google/revocation-finished))
  (let [db (:conn tx)
        held (:refresh_token (first (query db "select refresh_token from google_revocation where retry_ref = ? and member = ?"
                                           retry-ref member)))
        outcome (cond
                  (nil? held) "not_found"

                  (not= presented held) "revocation_pending"

                  (= "transient" upstream)
                  (do (sq/execute! db ["update google_revocation set attempts = attempts + 1, updated = ? where retry_ref = ?"
                                       (now tx) retry-ref])
                      "revocation_pending")

                  :else
                  (do (sq/execute! db ["delete from google_revocation where retry_ref = ?" retry-ref])
                      "revoked"))]
    (audit! tx actor member "revocation" {:outcome outcome :upstream upstream :retryRef retry-ref})
    {:outcome outcome}))

;; Credential use by the network

(defn- link-ids [db conn-id]
  (mapv :account_id (query db "select account_id from google_link where connection = ? order by account_id" conn-id)))

(defmethod store/command :google/credential-rotated
  [tx {:keys [connection generation predecessor refresh-token]}]
  (when-not (and (text? predecessor) (text? refresh-token))
    (refuse! :google/credential-rotated))
  (let [db (:conn tx)
        at (now tx)
        rotated (:rows-changed
                 (sq/execute! db ["update google_connection set refresh_token = ?, generation = generation + 1, updated = ?
                                   where id = ? and generation = ? and working = 1"
                                  refresh-token at connection generation]))
        pending (when-not (= 1 rotated)
                  (first (query db "select retry_ref, member from google_revocation where refresh_token = ?" predecessor)))]
    (cond
      (= 1 rotated)
      (do (audit! tx nil nil "credential-rotated" {:accountIds (link-ids db connection)})
          {:outcome "rotated" :generation (inc generation)})

      pending
      (do (sq/execute! db ["update google_revocation set refresh_token = ?, updated = ? where retry_ref = ?"
                           refresh-token at (:retry_ref pending)])
          (audit! tx nil (:member pending) "credential-rotated" {:retryRef (:retry_ref pending)})
          {:outcome "revoking"})

      :else {:outcome "stale"})))

(defmethod store/command :google/credential-invalid
  [tx {:keys [connection generation]}]
  (let [db (:conn tx)
        {:keys [rows-changed]}
        (sq/execute! db ["update google_connection set working = 0, updated = ?
                          where id = ? and generation = ? and working = 1"
                         (now tx) connection generation])]
    (if (= 1 rows-changed)
      (do (sq/execute! db ["update google_link set state = 'reconnect_required', revision = ?, updated = ?
                            where connection = ?"
                           (revision) (now tx) connection])
          (audit! tx nil nil "credential-invalid" {:accountIds (link-ids db connection)})
          {:outcome "invalidated"})
      {:outcome "stale"})))

;; Calendars

(defn- calendar-ids [db account-id]
  (into {} (map (juxt :google_id :calendar_id))
        (query db "select google_id, calendar_id from google_calendar where account_id = ?" account-id)))

(defmethod store/command :google/calendar-ids
  [tx {:keys [member account-id google-ids]}]
  (when-not (and (sequential? google-ids) (every? text? google-ids))
    (refuse! :google/calendar-ids))
  (let [db (:conn tx)]
    (if-not (member-link db member account-id)
      {:outcome "not_found"}
      (let [known (calendar-ids db account-id)]
        (doseq [gid (distinct google-ids)
                :when (not (known gid))]
          (sq/execute! db ["insert into google_calendar (calendar_id, account_id, google_id) values (?, ?, ?)"
                           (google/mint-id "cal_") account-id gid]))
        {:outcome "ok" :calendar-ids (select-keys (calendar-ids db account-id) google-ids)}))))

(defmethod store/command :google/select
  [tx {:keys [actor member account-id discovered session-resolve session-unlock!] :as cmd}]
  (let [db (:conn tx)
        link (member-link db member account-id)
        session-info (when (and link session-resolve) (session-resolve))
        foreign? (= :foreign (:status session-info))
        discovered (if session-resolve
                     (when (= :reported (:status session-info))
                       (:candidates session-info))
                     discovered)
        own (set (vals (when link (calendar-ids db account-id))))
        discovered (filter #(own (:calendar-id %)) discovered)
        {:keys [error selected]}
        (when (and link (not foreign?))
          (let [res (google/selection link discovered (select-keys cmd [:revision :selections]))]
            (cond
              (#{"reconnect_required" "stale_form"} (:error res)) res
              (and session-resolve (not= :reported (:status session-info))) {:error "stale_form"}
              :else res)))
        result (cond
                 (or (nil? link) foreign?) {:outcome "not_found"}
                 error {:outcome error}
                 :else
                 (let [by-id (into {} (map (juxt :calendar-id identity)) discovered)
                       new-revision (revision)]
                   (sq/execute! db ["delete from google_selection where calendar_id in
                                     (select calendar_id from google_calendar where account_id = ?)"
                                    account-id])
                   (doseq [{:keys [calendar-id access]} selected
                           :let [{:keys [name access-role]} (by-id calendar-id)]]
                     (sq/execute! db ["insert into google_selection (calendar_id, name, access_role, access)
                                       values (?, ?, ?, ?)"
                                      calendar-id name access-role access]))
                   (sq/execute! db ["update google_link set revision = ?, updated = ? where account_id = ?"
                                    new-revision (now tx) account-id])
                   {:outcome "saved" :selected selected :revision new-revision}))]
    (when (and session-unlock! (not= "saved" (:outcome result)))
      (session-unlock!))
    (audit! tx actor member "calendars"
            (cond-> {:outcome (:outcome result) :accountId account-id}
              selected (assoc :calendarIds (mapv :calendar-id selected))))
    result))

(defmethod store/command :google/label
  [tx {:keys [actor member account-id label]}]
  (let [db (:conn tx)
        outcome (cond
                  (not (member-link db member account-id)) "not_found"
                  (google/label-error label) "malformed"
                  :else (do (sq/execute! db ["update google_link set label = ?, updated = ? where account_id = ?"
                                             label (now tx) account-id])
                            "saved"))]
    (audit! tx actor member "label" {:outcome outcome :accountId account-id})
    {:outcome outcome}))

;; Reads

(defn member-accounts
  "Returns `member`'s links as `{:account-id :label :state}`, ordered by
  account ID. A link whose disconnect awaits revocation is not a link."
  [db member]
  (mapv (fn [row]
          {:account-id (:account_id row)
           :label      (:label row)
           :state      (google/link-state {:state (:state row) :selected (:selected row)})})
        (query db "select l.account_id, l.label, l.state,
                          (select count(*) from google_selection s join google_calendar c using (calendar_id)
                           where c.account_id = l.account_id) as selected
                   from google_link l where l.member = ? order by l.account_id"
               member)))

(defn- selections [db account-id]
  (mapv (fn [row]
          {:calendar-id (:calendar_id row)
           :name        (:name row)
           :access      (:access row)
           :access-role (:access_role row)})
        (query db "select s.* from google_selection s join google_calendar c using (calendar_id)
                   where c.account_id = ? order by s.rowid"
               account-id)))

(defn account
  "Returns `member`'s link `account-id` as `{:account-id :label :state
  :ceiling :revision :credential-ceiling :selections}`, or nil when it is
  not the member's. `:selections` holds `{:calendar-id :name :access
  :access-role}` in the order the member saved them."
  [db member account-id]
  (when-let [link (member-link db member account-id)]
    (-> (select-keys link [:account-id :label :state :ceiling :revision])
        (assoc :credential-ceiling (google/credential-ceiling (:credential link))
               :selections (selections db account-id)))))

(defn calendars
  "Returns `member`'s selected calendars of link `account-id` with their
  effective access as `{:calendars [{:calendar-id :name :access}]}`, in
  the order the member saved them, omitting calendars whose access is off, or `{:error e}` with
  `not_found` or `reconnect_required`."
  [db member account-id]
  (let [{:keys [state ceiling credential] :as link} (member-link db member account-id)]
    (cond
      (nil? link) {:error "not_found"}
      (= "reconnect_required" state) {:error "reconnect_required"}
      :else {:calendars (vec (for [s (selections db account-id)
                                   :let [access (google/effective-access (assoc s :ceiling ceiling :credential credential))]
                                   :when (not= "off" access)]
                               {:calendar-id (:calendar-id s) :name (:name s) :access access}))})))

(defn authorization
  "Returns the facts an authorization of `member`'s link `account-id`
  checks, or nil when the link is not the member's: `{:state :ceiling
  :credential {:scopes :working} :selected n :calendar c}`. `:selected` is
  the number of selected calendars. `:calendar` is the selection of
  `calendar-id` on this link as `{:access :access-role :google-id}`, or
  nil when it is not selected. `:google-id` is a Google calendar ID; it
  never goes into a log or audit row."
  [db member account-id calendar-id]
  (when-let [link (member-link db member account-id)]
    (let [selected (query db "select s.calendar_id, s.access, s.access_role, c.google_id
                              from google_selection s join google_calendar c using (calendar_id)
                              where c.account_id = ?"
                          account-id)
          calendar (first (filter #(= calendar-id (:calendar_id %)) selected))]
      (assoc (select-keys link [:state :ceiling :credential])
             :selected (count selected)
             :calendar (when calendar
                         {:access      (:access calendar)
                          :access-role (:access_role calendar)
                          :google-id   (:google_id calendar)})))))

(defn link-generation
  "Returns `{:connection id :generation n}` for `member`'s link
  `account-id`, or nil when the link is not the member's."
  [db member account-id]
  (when-let [row (first (query db "select l.connection, c.generation
                                   from google_link l join google_connection c on c.id = l.connection
                                   where l.account_id = ? and l.member = ?"
                               account-id member))]
    {:connection (:connection row)
     :generation (:generation row)}))

(defn pending-revocations
  "Returns `member`'s pending revocations as `{:retry-ref :label :attempts
  :created}`, oldest first."
  [db member]
  (mapv (fn [row] {:retry-ref (:retry_ref row) :label (:label row) :attempts (:attempts row) :created (:created row)})
        (query db "select retry_ref, label, attempts, created from google_revocation
                   where member = ? order by created, retry_ref"
               member)))

(defn link-credential
  "Returns the stored refresh credential behind `member`'s link
  `account-id` as `{:connection :generation :refresh-token :scopes :issuer
  :client-id :subject}`, for a token refresh, or nil when the link is not
  the member's, needs reconnecting, or its credential no longer works.
  Pass `:connection`, `:generation` and the presented `:refresh-token`
  back with the refresh's outcome."
  [db member account-id]
  (when-let [row (first (query db "select c.id, c.generation, c.refresh_token, c.scopes, c.issuer, c.client_id, c.subject
                                   from google_link l join google_connection c on c.id = l.connection
                                   where l.account_id = ? and l.member = ? and l.state = 'ok' and c.working = 1"
                               account-id member))]
    {:connection    (:id row)
     :generation    (:generation row)
     :refresh-token (:refresh_token row)
     :scopes        (json/parse-string (:scopes row))
     :issuer        (:issuer row)
     :client-id     (:client_id row)
     :subject       (:subject row)}))

(defn revocation-credential
  "Returns the refresh credential of `member`'s pending revocation
  `retry-ref` as `{:refresh-token :issuer :client-id :subject}`, or nil
  when the record does not exist or is another member's. Revoke with
  exactly this credential."
  [db member retry-ref]
  (when-let [row (first (query db "select refresh_token, issuer, client_id, subject from google_revocation
                                   where retry_ref = ? and member = ?"
                               retry-ref member))]
    {:refresh-token (:refresh_token row)
     :issuer        (:issuer row)
     :client-id     (:client_id row)
     :subject       (:subject row)}))

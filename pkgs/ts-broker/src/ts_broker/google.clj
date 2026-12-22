(ns ts-broker.google
  "Pure rules of Google connections and member links: scope ceilings,
  what a consent does to the stored refresh credential, effective
  Calendar access, calendar selection, and opaque IDs.

  Access levels are the strings `off`, `read` and `edit`. The contract is
  `broker-accounts-ui/1` and `ward-identity/1` in the ward connectors work
  item."
  (:require
   [clojure.set :as set])
  (:import
   [java.security SecureRandom]))

(def scope-openid "openid")
(def scope-list "https://www.googleapis.com/auth/calendar.calendarlist.readonly")
(def scope-events "https://www.googleapis.com/auth/calendar.events")
(def scope-events-read "https://www.googleapis.com/auth/calendar.events.readonly")

(def ^:private implied-scopes
  "Scopes that a granted scope also grants."
  {scope-events #{scope-events-read}})

(def access-rank
  "Order of the access levels."
  {"off" 0 "read" 1 "edit" 2})

(defn lower-access
  "Returns the lowest of `accesses`."
  [& accesses]
  (apply min-key access-rank accesses))

(defn scope-ceiling
  "Returns the Calendar access that the granted `scopes` allow, or nil
  when they allow none."
  [scopes]
  (let [s (set scopes)]
    (cond
      (s scope-events) "edit"
      (s scope-events-read) "read")))

(defn covers?
  "Returns true when the `granted` scopes grant every scope in `held`,
  implied scopes included."
  [granted held]
  (set/subset? (set held) (into (set granted) (mapcat implied-scopes) granted)))

(defn credential-ceiling
  "Returns what a stored refresh credential allows: its scope ceiling
  while it works, else `off`."
  [{:keys [scopes working]}]
  (if working (or (scope-ceiling scopes) "off") "off"))

(def ^:private role-cap
  {"owner" "edit" "writer" "edit" "reader" "read" "freeBusyReader" "off"})

(defn effective-access
  "Returns the access to a selected calendar at use time: the lowest of the
  selection, the link's ceiling, the stored credential's ceiling and the
  calendar's last known Google `accessRole`."
  [{:keys [access ceiling credential access-role]}]
  (lower-access access ceiling (credential-ceiling credential) (role-cap access-role "off")))

(defn link-state
  "Returns the state that discovery and the socket show for a link."
  [{:keys [state selected]}]
  (cond
    (= "reconnect_required" state) "reconnect_required"
    (zero? selected) "disabled"
    :else "connected"))

(defn- credential-change
  "Returns what consent does to the subject's stored credential
  `connection`: `created`, `kept` or `replaced`, or nil when it leaves no
  working credential. A grant replaces a working credential only when it
  covers its scopes."
  [connection {:keys [refresh-token? scopes]}]
  (cond
    (and (not refresh-token?) (not (:working connection))) nil
    (nil? connection) "created"
    (not refresh-token?) "kept"
    (not (:working connection)) "replaced"
    (covers? scopes (:scopes connection)) "replaced"
    :else "kept"))

(defn consent
  "Returns what a verified consent does, from facts read in the transaction
  that applies it:

  | key               | description |
  |-------------------|-------------|
  | `:intent`         | `add` or `reconnect` |
  | `:scopes`         | Scopes Google granted |
  | `:refresh-token?` | True when Google returned a refresh token |
  | `:pending?`       | True when the subject has a pending revocation |
  | `:target`         | For reconnect, the caller's link as `{:same-subject? b}`, or nil |
  | `:connection`     | The subject's stored credential `{:scopes :working}`, or nil |
  | `:own-link`       | The account ID of the caller's link to the subject, or nil |

  Returns `{:outcome o}`. A refusal is one of `insufficient_scope`,
  `revocation_pending`, `not_found`, `wrong_account`, `already_linked`
  (with `:account-id`) and `no_refresh_token`. `linked` and `reconnected`
  add `:credential` and the link's `:ceiling`: this consent's own grant,
  capped by the credential stored after it."
  [{:keys [intent scopes pending? target connection own-link] :as facts}]
  (let [reconnect? (= "reconnect" intent)
        granted (set scopes)
        change (credential-change connection facts)]
    (cond
      (not (and (granted scope-openid) (granted scope-list) (scope-ceiling scopes)))
      {:outcome "insufficient_scope"}

      pending? {:outcome "revocation_pending"}
      (and reconnect? (nil? target)) {:outcome "not_found"}
      (and reconnect? (not (:same-subject? target))) {:outcome "wrong_account"}
      (and (not reconnect?) own-link) {:outcome "already_linked" :account-id own-link}
      (nil? change) {:outcome "no_refresh_token"}

      :else
      (let [stored (if (= "kept" change) (:scopes connection) scopes)]
        {:outcome    (if reconnect? "reconnected" "linked")
         :credential change
         :ceiling    (lower-access (scope-ceiling scopes) (or (scope-ceiling stored) "off"))}))))

(def ^:private id-patterns
  {"acct_" #"acct_[a-z2-7]{20,32}"
   "cal_"  #"cal_[a-z2-7]{20,32}"
   "rvk_"  #"rvk_[a-z2-7]{20,32}"})

(defn id?
  "Returns true when `s` is an opaque ID with `prefix`: `acct_`, `cal_` or
  `rvk_`."
  [prefix s]
  (boolean (and (string? s) (re-matches (id-patterns prefix) s))))

(def ^:private base32 "abcdefghijklmnopqrstuvwxyz234567")

(defn mint-id
  "Returns a new opaque ID: `prefix` and 26 base32 characters, 130 random
  bits."
  [prefix]
  (let [b (byte-array 17)
        _ (.nextBytes (SecureRandom.) b)
        n (BigInteger. 1 b)]
    (apply str prefix (for [i (range 26)]
                        (nth base32 (.intValue (.and (.shiftRight n (* 5 i)) (BigInteger/valueOf 31))))))))

(defn label-error
  "Returns why `label` is not a link label, or nil. A label is nil, or 1
  to 128 characters without control or bidirectional override
  characters."
  [label]
  (when-not (or (nil? label)
                (and (string? label)
                     (<= 1 (count label) 128)
                     (not (re-find #"[\x{0}-\x{1f}\x{7f}-\x{9f}\x{202a}-\x{202e}\x{2066}-\x{2069}]" label))))
    "label"))

(defn selection
  "Returns the result of a calendar picker submission: `{:error e}` or
  `{:selected [{:calendar-id :access}]}` with the calendars not off.

  `link` is `{:state :ceiling :credential :revision}`. `discovered` lists
  `{:calendar-id :access-role}` from this link's setup session.
  `submission` is `{:revision :selections [{:calendar-id :access}]}`.
  Errors in check order: `reconnect_required`, `stale_form`, `malformed`,
  `unknown_calendar`, `above_ceiling`."
  [link discovered {:keys [revision selections]}]
  (let [roles (into {} (map (juxt :calendar-id :access-role)) discovered)
        bad? (fn [{:keys [calendar-id access]}]
               (not (and (id? "cal_" calendar-id) (access-rank access))))
        above? (fn [{:keys [calendar-id access]}]
                 (> (access-rank access)
                    (access-rank (effective-access {:access      "edit"
                                                    :ceiling     (:ceiling link)
                                                    :credential  (:credential link)
                                                    :access-role (roles calendar-id)}))))]
    (cond
      (= "reconnect_required" (:state link)) {:error "reconnect_required"}
      (not= (:revision link) revision) {:error "stale_form"}
      (not (and (sequential? selections) (every? map? selections))) {:error "malformed"}
      (some bad? selections) {:error "malformed"}
      (not= (count selections) (count (distinct (map :calendar-id selections)))) {:error "malformed"}
      (some #(not (contains? roles (:calendar-id %))) selections) {:error "unknown_calendar"}
      (some above? selections) {:error "above_ceiling"}
      :else {:selected (vec (for [s selections :when (not= "off" (:access s))]
                              (select-keys s [:calendar-id :access])))})))

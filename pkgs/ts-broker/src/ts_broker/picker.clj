(ns ts-broker.picker
  "Calendar picker page, authenticated discovery SSE stream, and selection
  save action for `broker-accounts-ui/1` and `setup-report/1`.

  Serves:
  - `GET /accounts/google/<accountId>/calendar` (shell page with no side effects)
  - `POST /accounts/google/<accountId>/calendar` (discovery start + authenticated
    SSE stream, or reconnect stream for an existing `setup` session)
  - `POST /accounts/action/google-calendars` (atomic selection save)

  Every handler expects the caller's request to have passed the broker's
  Tailscale login, member table, method, and Datastar CSRF gates. Every
  response carries `Cache-Control: no-store` and framing denial headers.
  No Google calendar ID, Google subject, email, OAuth token, Swamp token,
  or Swamp run ID ever enters HTML, SSE signals, audit rows, or logs."
  (:require
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [hiccup2.core :as h]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [ts-broker.connections :as connections]
   [ts-broker.connectors :as connectors]
   [ts-broker.discovery :as discovery]
   [ts-broker.google :as google]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream InputStream StringReader]
   [java.net URLDecoder URLEncoder]
   [java.nio ByteBuffer]
   [java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets]
   [java.time Duration]
   [java.util Locale]
   [java.util.zip GZIPOutputStream]))

(def action-path
  "HTTP path of the calendar selection save action."
  "/accounts/action/google-calendars")

(def css
  "Dedicated responsive stylesheet rules for the calendar picker."
  (slurp (io/resource "ts_broker/picker.css")))

(def ^:private picker-uri-re #"/accounts/google/([^/]+)/calendar")
(def ^:private setup-id-re #"stp_[a-z2-7]{20,32}")
(def ^:private origin-re #"https://[a-z0-9](?:[a-z0-9.-]*[a-z0-9])?")
(def ^:private access-key-re #"access\[([^\]]+)\]")
(def ^:private max-body-bytes 262144)
(def ^:private default-read-wait (Duration/ofSeconds 2))
(def ^:private default-write-wait (Duration/ofSeconds 10))
(def ^:private callback-suffix "/oauth/google/callback")

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(def ^:private security-headers
  {"Cache-Control"           "no-store"
   "Content-Security-Policy" "frame-ancestors 'none'"
   "X-Frame-Options"         "DENY"})

(def ^:private return-packages
  {"live" "com.outskirtslabs.mycroft"
   "dev"  "com.outskirtslabs.mycroft.dev"})

;; Route matching and return links

(defn picker-path?
  "Returns the `<accountId>` segment when `uri` matches
  `/accounts/google/<segment>/calendar`, else nil."
  [uri]
  (when (string? uri)
    (second (re-matches picker-uri-re uri))))

(defn route?
  "Returns true when `uri` is handled by [[handle]]."
  [uri]
  (or (= action-path uri) (some? (picker-path? uri))))

(defn- decode-utf8-bytes [^bytes bs]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap bs)))
    (catch Exception _ nil)))

(defn- decode-url-strict [s]
  (try
    (let [latin1 (URLDecoder/decode (str s) "ISO-8859-1")
          bytes (.getBytes latin1 StandardCharsets/ISO_8859_1)]
      (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                      (.onMalformedInput CodingErrorAction/REPORT)
                      (.onUnmappableCharacter CodingErrorAction/REPORT))
                    (ByteBuffer/wrap bytes))))
    (catch IllegalArgumentException e
      (throw (ex-info "Malformed URL encoding." {:type ::bad-request} e)))
    (catch CharacterCodingException e
      (throw (ex-info "Malformed URL encoding." {:type ::bad-request} e)))))

(defn- parse-query-pairs
  "Parses URL-encoded `s` into a vector of `[k v]` string pairs. Throws
  `::bad-request` on invalid encoding."
  [s]
  (if (or (nil? s) (empty? s))
    []
    (into []
          (keep (fn [pair]
                  (let [[k v] (str/split pair #"=" 2)]
                    (when-not (str/blank? k)
                      [(decode-url-strict k) (decode-url-strict (or v ""))]))))
          (str/split (str s) #"&"))))

(defn return-variant
  "Returns `\"live\"` or `\"dev\"` when raw query string `query` carries
  exactly one `return` parameter with that exact value, else nil."
  [query]
  (let [pairs (try (parse-query-pairs query) (catch Exception _ nil))
        vals (when pairs (keep (fn [[k v]] (when (= "return" k) v)) pairs))]
    (when (and (= 1 (count vals)) (contains? return-packages (first vals)))
      (first vals))))

(defn- valid-origin? [origin]
  (and (string? origin)
       (boolean (re-matches origin-re origin))
       (not (str/includes? origin ".."))))

(defn return-link
  "Returns the fixed Android `intent://connectors` link for broker
  `origin` and raw query string `query`, or nil when `origin` or the
  `return` variant is absent or invalid."
  [origin query]
  (when-let [variant (and (valid-origin? origin) (return-variant query))]
    (let [pkg (return-packages variant)
          fallback (URLEncoder/encode (str origin "/accounts") "UTF-8")]
      (str "intent://connectors#Intent;scheme=mycroft;package=" pkg
           ";S.browser_fallback_url=" fallback ";end"))))

(defn- broker-origin [ctx]
  (let [explicit (or (:origin ctx) (get-in ctx [:connectors :origin]))
        redirect-uri (get-in ctx [:connectors :coordinator :oauth :redirect-uri])
        derived (when (and (string? redirect-uri) (str/ends-with? redirect-uri callback-suffix))
                  (subs redirect-uri 0 (- (count redirect-uri) (count callback-suffix))))
        candidate (or explicit derived)]
    (when (valid-origin? candidate) candidate)))

(defn account-path
  "Returns `/accounts/google/<accountId>`, preserving valid `variant`."
  ([account-id] (account-path account-id nil))
  ([account-id variant]
   (cond-> (str "/accounts/google/" account-id)
     (contains? return-packages variant) (str "?return=" variant))))

(defn calendar-path
  "Returns `/accounts/google/<accountId>/calendar`, preserving valid
  `variant`."
  ([account-id] (calendar-path account-id nil))
  ([account-id variant]
   (cond-> (str "/accounts/google/" account-id "/calendar")
     (contains? return-packages variant) (str "?return=" variant))))

(defn- accounts-path [variant]
  (cond-> "/accounts"
    (contains? return-packages variant) (str "?return=" variant)))

(defn- google-accounts-path [variant]
  (cond-> "/accounts/google"
    (contains? return-packages variant) (str "?return=" variant)))

;; HTTP helpers

(defn- gzip [^String s]
  (let [out (ByteArrayOutputStream.)]
    (with-open [z (GZIPOutputStream. out)]
      (.write z (.getBytes s StandardCharsets/UTF_8)))
    (.toByteArray out)))

(defn- accepts-gzip? [request]
  (boolean (some->> (get-in request [:headers "accept-encoding"])
                    (re-find #"(?i)\bgzip\b"))))

(defn- media-type [content-type]
  (when (string? content-type)
    (-> content-type
        (str/split #";" 2)
        first
        str/trim
        (.toLowerCase Locale/ROOT))))

(defn- text-response [status reason message]
  {:status  status
   :headers (assoc security-headers "Content-Type" "text/plain; charset=utf-8")
   :body    (str message " (" reason ")\n")})

(defn- html-response [request body]
  (let [gzip? (accepts-gzip? request)]
    {:status  200
     :headers (cond-> (assoc security-headers
                             "Content-Type" "text/html; charset=utf-8"
                             "Vary"         "Accept-Encoding")
                gzip? (assoc "Content-Encoding" "gzip"))
     :body    (if gzip? (gzip body) body)}))

(defn- sse-options [request opts]
  (cond-> (assoc opts :headers (assoc security-headers "Vary" "Accept-Encoding"))
    (accepts-gzip? request) (assoc hk-gen/write-profile hk-gen/gzip-profile)))

(defn- read-body-bytes [body]
  (cond
    (nil? body) (byte-array 0)
    (bytes? body) (if (> (alength ^bytes body) max-body-bytes)
                    (throw (ex-info "Request body too large." {:type ::bad-request}))
                    body)
    (string? body) (let [bs (.getBytes ^String body StandardCharsets/UTF_8)]
                     (if (> (alength bs) max-body-bytes)
                       (throw (ex-info "Request body too large." {:type ::bad-request}))
                       bs))
    (instance? InputStream body)
    (with-open [^InputStream in body]
      (let [bs (.readNBytes in (inc (long max-body-bytes)))]
        (when (> (alength bs) max-body-bytes)
          (throw (ex-info "Request body too large." {:type ::bad-request})))
        bs))
    :else (throw (ex-info "Unsupported request body." {:type ::bad-request}))))

(defn- parse-json-object [s]
  (try
    (binding [factory/*json-factory* strict-json]
      (let [[m & more] (doall (json/parsed-seq (StringReader. s)))]
        (when (and (map? m) (empty? more)) m)))
    (catch Exception _ nil)))

(defn- log-error! [stage reason]
  (binding [*out* *err*]
    (println (str "ts-broker: picker " stage " failed (" reason ")"))))

;; Store access

(defn- read-account [ctx member account-id]
  (let [store (:store ctx)
        wait (or (:picker-read-wait ctx) default-read-wait)]
    (when-not store
      (throw (ex-info "Store is missing from context." {:type ::unavailable})))
    (store/read store wait #(connections/account % member account-id))))

(defn- configured? [ctx]
  (connectors/google-configured? ctx))

;; Pure view helpers

(def ^:private role-labels
  {"owner"          "Owner"
   "writer"         "Writer"
   "reader"         "Reader"
   "freeBusyReader" "Free/busy only"})

(def ^:private access-labels
  {"off"  "Off"
   "read" "Read"
   "edit" "Edit"})

(def ^:private discovery-error-messages
  {"superseded"         "A newer calendar refresh started for this account."
   "swamp_unavailable"  "Could not reach the calendar service. Try again in a moment."
   "start_refused"      "Calendar discovery could not start. Try again in a moment."
   "provider"           "Google did not return your calendar list. Try again in a moment."
   "connector"          "The calendar request could not be completed. Try again in a moment."
   "too_many"           "This Google account has more than 500 calendars, which exceeds the picker limit."
   "pages"              "This Google account has too many calendar pages to load."
   "too_large"          "The calendar list returned by Google was too large to load."
   "not_found"          "This Google account is no longer linked."
   "reconnect_required" "This Google account needs to be reconnected before choosing calendars."
   "definition"         "Calendar integration is not configured for your member account."
   "busy"               "Too many calendar refreshes are in progress. Try again in a moment."
   "unavailable"        "Calendar discovery is temporarily unavailable. Try again in a moment."})

(def ^:private save-error-messages
  {"reconnect_required" "This Google account needs to be reconnected before saving calendars."
   "stale_form"         "This calendar list is out of date. Refresh calendars before saving again."
   "malformed"          "The submitted calendar selection was invalid. Refresh calendars and try again."
   "unknown_calendar"   "One of the selected calendars is not in the current list. Refresh calendars and try again."
   "above_ceiling"      "One of the selected permissions exceeds what Google or this link allows. Refresh calendars and try again."
   "unavailable"        "Could not save your calendar selections right now. Reload and try again."})

(defn- calendar-max-access [account access-role]
  (let [cred {:scopes (case (:credential-ceiling account)
                        "edit" [google/scope-events]
                        "read" [google/scope-events-read]
                        [])
              :working (not= "off" (:credential-ceiling account))}]
    (google/effective-access {:access      "edit"
                              :ceiling     (:ceiling account)
                              :credential  cred
                              :access-role access-role})))

(defn- cap-reason [access-role max-access]
  (cond
    (= "freeBusyReader" access-role)
    "Free/busy only in Google. Cannot be read or edited by Mycroft."

    (= "off" max-access)
    "This account connection cannot access calendars until reconnected."

    (and (= "read" max-access) (= "reader" access-role))
    "Google grants read-only access to this calendar."

    (= "read" max-access)
    "This account connection is capped at read-only access."

    :else nil))

(defn- duplicate-name-counts [candidates]
  (frequencies (map #(or (:name %) "Unnamed calendar") candidates)))

(defn- saved-access-map [account]
  (into {} (map (juxt :calendar-id :access)) (:selections account)))

(defn- refresh-expr [account-id variant]
  (str "@post('" (calendar-path account-id variant) "', {payload: {}, retryMaxCount: 0})"))

(defn- resume-expr [account-id variant setup-ref]
  (str "@post('" (calendar-path account-id variant) "', {payload: {setup: '" setup-ref "'}, retryMaxCount: 0})"))

(defn- save-expr []
  (str "@post('" action-path "', {contentType: 'form', retryMaxCount: 0})"))

(defn- return-anchor [origin variant]
  (when-let [href (when variant (return-link origin (str "return=" variant)))]
    [:a.button-link {:href href} "Return to Mycroft"]))

(defn- picker-feedback [outcome message kind]
  [:div#picker-feedback.feedback
   (cond-> {:role (if (= :error kind) "alert" "status")
            :data-ignore-morph true}
     outcome (assoc :data-outcome outcome))
   (when message
     [:div {:class (if (= :ok kind) "message ok" "message")}
      [:p message]])])

(defn- calendar-fieldset
  [account saved-by-id dup-counts seen-counts {:keys [calendar-id name access-role]}]
  (let [display-name (or name "Unnamed calendar")
        total-dups (get dup-counts display-name 1)
        dup-index (when (> total-dups 1) (get (swap! seen-counts update display-name (fnil inc 0)) display-name))
        max-access (calendar-max-access account access-role)
        max-rank (google/access-rank max-access)
        saved (get saved-by-id calendar-id)
        checked (if saved (google/lower-access saved max-access) "off")
        downgraded? (and saved (> (google/access-rank saved) max-rank))
        hint (cap-reason access-role max-access)
        hint-id (when hint (str "hint-" calendar-id))
        note-id (when downgraded? (str "downgrade-" calendar-id))
        described-by (not-empty (str/join " " (remove nil? [hint-id note-id])))]
    [:fieldset.picker-calendar {:data-calendar-id calendar-id}
     [:legend
      [:span.picker-cal-name display-name]
      (when dup-index
        [:span.pill.picker-dup (str "Duplicate " dup-index " of " total-dups)])
      [:code.picker-id calendar-id]
      [:span.pill (role-labels access-role access-role)]]
     [:div.picker-options
      (for [level ["off" "read" "edit"]
            :let [id (str "cal-" calendar-id "-" level)
                  disabled? (> (google/access-rank level) max-rank)]]
        [:label.picker-choice {:for id}
         [:input (cond-> {:id    id
                          :type  "radio"
                          :name  (str "access[" calendar-id "]")
                          :value level}
                   (= checked level) (assoc :checked true)
                   disabled? (assoc :disabled true)
                   described-by (assoc :aria-describedby described-by))]
         [:span (access-labels level)]])]
     (when downgraded?
       [:p.picker-note.warn-text {:id note-id}
        (str "Previously " saved "; now capped at " max-access ".")])
     (when hint
       [:p.picker-hint.muted {:id hint-id} hint])]))

(defn- picker-form-panel
  [{:keys [account setup-ref candidates variant origin]}]
  (let [account-id (:account-id account)
        saved-by-id (saved-access-map account)
        dup-counts (duplicate-name-counts candidates)
        seen-counts (atom {})]
    [:section#picker-panel
     [:form#picker-form
      {:method                  "post"
       :action                  action-path
       :aria-labelledby         "picker-heading"
       :data-ignore-morph       true
       :data-indicator          "_saving"
       :data-on:submit__prevent (save-expr)}
      [:input {:type "hidden" :name "accountId" :value account-id}]
      [:input {:type "hidden" :name "formAccountId" :value account-id}]
      [:input {:type "hidden" :name "setup" :value setup-ref}]
      [:input {:type "hidden" :name "revision" :value (:revision account)}]
      (when variant
        [:input {:type "hidden" :name "return" :value variant}])
      (if (seq candidates)
        [:div.picker-list
         (for [c candidates]
           (calendar-fieldset account saved-by-id dup-counts seen-counts c))]
        [:p.muted "No calendars were found on this Google account."])
      (picker-feedback nil nil :status)
      [:div.form-footer.picker-actions
       [:button {:type "submit" :data-attr:disabled "$_saving"} "Save calendars"]
       [:button {:type           "button"
                 :data-indicator "_refreshing"
                 :data-attr:disabled "$_refreshing"
                 :data-on:click  (refresh-expr account-id variant)}
        "Refresh calendars"]
       [:a.button-link {:href (account-path account-id variant)} "Back to account"]
       (return-anchor origin variant)]]]))

(defn- loading-panel [account-id variant setup-ref origin]
  [:section#picker-panel (when setup-ref {:data-setup setup-ref})
   [:div.picker-loading
    [:progress {:aria-label "Loading calendars"} "Loading"]
    [:p "Loading calendars from Google..."]
    [:p.picker-note {:role "alert" :data-show "$_streamError"}
     (if setup-ref
       "Connection interrupted while waiting for Google. Resume loading to check this refresh."
       "Could not start loading calendars. Retry discovery to try again.")]]
   (picker-feedback nil nil :status)
   [:div.picker-actions
    (if setup-ref
      [:button {:type           "button"
                :data-indicator "_resuming"
                :data-attr:disabled "$_resuming"
                :data-on:click  (resume-expr account-id variant setup-ref)}
       "Resume loading"]
      [:button {:type           "button"
                :data-indicator "_refreshing"
                :data-attr:disabled "$_refreshing"
                :data-on:click  (refresh-expr account-id variant)}
       "Retry discovery"])
    [:a.button-link {:href (account-path account-id variant)} "Back to account"]
    (return-anchor origin variant)]])

(defn- reconnect-panel [account-id variant origin]
  [:section#picker-panel
   (picker-feedback "reconnect_required" (discovery-error-messages "reconnect_required") :error)
   [:div.picker-actions
    [:a.button-link {:href (account-path account-id variant)} "Reconnect account"]
    [:a.button-link {:href (google-accounts-path variant)} "All Google accounts"]
    (return-anchor origin variant)]])

(defn- failure-panel [account-id reason message variant origin retry?]
  [:section#picker-panel
   (picker-feedback reason message :error)
   [:div.picker-actions
    (when retry?
      [:button {:type           "button"
                :data-indicator "_refreshing"
                :data-attr:disabled "$_refreshing"
                :data-on:click  (refresh-expr account-id variant)}
       "Retry discovery"])
    (when (not= "not_found" reason)
      [:a.button-link {:href (account-path account-id variant)} "Back to account"])
    [:a.button-link {:href (google-accounts-path variant)} "All Google accounts"]
    (return-anchor origin variant)]])

(defn- saved-panel [account selected variant origin]
  (let [account-id (:account-id account)
        n (count selected)
        msg (cond
              (zero? n) "Calendar turned off for this account. Your Google connection stays linked."
              (= 1 n) "Saved 1 calendar."
              :else (str "Saved " n " calendars."))
        by-id (into {} (map (juxt :calendar-id identity)) (:selections account))]
    [:section#picker-panel
     (picker-feedback "saved" msg :ok)
     (if (seq selected)
       [:ul.picker-summary
        (for [{:keys [calendar-id access]} selected
              :let [row (by-id calendar-id)
                    display-name (or (:name row) "Unnamed calendar")]]
          [:li
           [:strong display-name] " "
           [:code.picker-id calendar-id] " "
           [:span.pill (access-labels access access)]])]
       [:p.muted "No calendars are enabled for Mycroft on this account."])
     [:div.picker-actions
      [:button {:type           "button"
                :data-indicator "_refreshing"
                :data-attr:disabled "$_refreshing"
                :data-on:click  (refresh-expr account-id variant)}
       "Refresh calendars"]
      [:a.button-link {:href (account-path account-id variant)} "Back to account"]
      [:a.button-link {:href (google-accounts-path variant)} "All Google accounts"]
      (return-anchor origin variant)]]))

(defn- shell-document [{:keys [assets account actor admin? variant origin auto-discover?]}]
  (let [account-id (:account-id account)
        label (or (:label account) "Google account")
        css-path (get-in assets [:css :path])
        js-path (get-in assets [:js :path])
        effective-cap (google/lower-access (:ceiling account) (:credential-ceiling account))]
    (str "<!doctype html>"
         (h/html
          [:html {:lang "en"}
           [:head
            [:meta {:charset "UTF-8"}]
            [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
            [:title "Choose calendars | Google Calendar"]
            (when css-path [:link {:rel "stylesheet" :href css-path}])
            (when js-path [:script {:type "module" :src js-path}])]
           [:body
            [:div#flash]
            [:main#morph
             [:header
              [:nav {:aria-label "Primary"}
               [:a {:href (accounts-path variant)} "Accounts"]
               [:a {:href (google-accounts-path variant)} "Google Calendar"]
               (when admin? [:a {:href "/admin"} "Administration"])]
              [:span.muted "Signed in as " actor]]
             [:div.picker-head
              [:h1#picker-heading "Choose calendars"]
              (return-anchor origin variant)]
             [:div.picker-meta
              [:strong label]
              [:code.picker-id account-id]
              (when (= "read" effective-cap)
                [:span.pill "Read-only connection"])]
             (cond
               (= "reconnect_required" (:state account))
               (reconnect-panel account-id variant origin)

               auto-discover?
               [:div {:data-signals "{_streamError: false}"
                      :data-on:datastar-fetch__document
                      "evt.detail.type === 'started' ? ($_streamError = false) : ((evt.detail.type === 'error' || evt.detail.type === 'retries-failed') && ($_streamError = true))"
                      :data-init (refresh-expr account-id variant)}
                (loading-panel account-id variant nil origin)]

               :else
               (failure-panel account-id "swamp_unavailable"
                              (discovery-error-messages "swamp_unavailable")
                              variant origin false))
             [:noscript
              [:p.message "This page needs JavaScript to load and save calendars."]]]]]))))

;; Page GET and SSE POST

(defn- query-param-single
  "Returns `[status value]` for parameter `k` in raw query string `qs`:
  `[:absent nil]`, `[:ok val]`, or `[:malformed nil]` on bad encoding or
  repeated occurrences."
  [qs k]
  (try
    (let [vals (keep (fn [[pk pv]] (when (= k pk) pv)) (parse-query-pairs qs))]
      (case (count vals)
        0 [:absent nil]
        1 [:ok (first vals)]
        [:malformed nil]))
    (catch Exception _
      [:malformed nil])))

(defn- post-setup-ref
  "Extracts optional `setup` reference from query string or body of a
  picker POST. Returns `[:absent nil]`, `[:ok stp]`, or `[:malformed nil]`."
  [request]
  (let [[q-status q-val] (query-param-single (:query-string request) "setup")
        raw-bytes (try (read-body-bytes (:body request)) (catch Exception _ ::bad))
        ct (media-type (get-in request [:headers "content-type"]))]
    (cond
      (= :malformed q-status) [:malformed nil]
      (= ::bad raw-bytes) [:malformed nil]
      (zero? (alength ^bytes raw-bytes)) [q-status q-val]
      :else
      (let [body-val
            (cond
              (= "application/json" ct)
              (if-let [text (decode-utf8-bytes raw-bytes)]
                (if-let [m (parse-json-object text)]
                  (let [v (get m "setup")]
                    (cond
                      (nil? v) [:absent nil]
                      (string? v) [:ok v]
                      :else [:malformed nil]))
                  [:malformed nil])
                [:malformed nil])

              (= "application/x-www-form-urlencoded" ct)
              (query-param-single (String. ^bytes raw-bytes StandardCharsets/ISO_8859_1) "setup")

              :else [:absent nil])]
        (cond
          (= :malformed (first body-val)) [:malformed nil]
          (and (= :ok q-status) (= :ok (first body-val)) (not= q-val (second body-val))) [:malformed nil]
          (= :ok q-status) [:ok q-val]
          :else body-val)))))

(defn- terminal-sse-response [request signals panel]
  (hk-gen/->sse-response
   request
   (sse-options request
                {hk-gen/on-open (fn [sse]
                                  (try
                                    (when signals
                                      (d*/patch-signals! sse (json/generate-string signals)))
                                    (when panel
                                      (d*/patch-elements! sse (str (h/html panel))
                                                          {d*/patch-mode d*/pm-replace}))
                                    (d*/close-sse! sse)
                                    (catch Exception _ nil)))})))

(defn- render-terminal-view [ctx member account-id setup-ref view variant origin]
  (case (:state view)
    "reported"
    (let [account (try
                    (read-account ctx member account-id)
                    (catch Exception e
                      (log-error! "stream-read" (or (some-> (ex-data e) :type name)
                                                    (.getSimpleName (class e))))
                      ::unavailable))]
      (cond
        (= ::unavailable account)
        [{"state" "failed" "reason" "unavailable"}
         (failure-panel account-id "unavailable" (discovery-error-messages "unavailable") variant origin true)]

        (nil? account)
        [{"state" "failed" "reason" "not_found"}
         (failure-panel account-id "not_found" (discovery-error-messages "not_found") variant origin false)]

        (= "reconnect_required" (:state account))
        [{"state" "failed" "reason" "reconnect_required"}
         (reconnect-panel account-id variant origin)]

        :else
        [(setup/picker-state view)
         (picker-form-panel {:account    account
                             :setup-ref  setup-ref
                             :candidates (:candidates view)
                             :variant    variant
                             :origin     origin})]))

    "failed"
    (let [reason (or (:failure view) "unavailable")
          msg (get discovery-error-messages reason "Calendar discovery failed. Try again.")]
      [(setup/picker-state view)
       (failure-panel account-id reason msg variant origin (not= "not_found" reason))])

    "expired"
    [(setup/picker-state view)
     (failure-panel account-id "expired"
                    "This calendar list expired before Google answered. Refresh to try again."
                    variant origin true)]

    [{"state" "failed" "reason" "unavailable"}
     (failure-panel account-id "unavailable" (discovery-error-messages "unavailable") variant origin true)]))

(defn- subscribe-sse-response [ctx request member account-id setup-ref variant origin show-loading?]
  (let [reg (get-in ctx [:connectors :setup-registry])
        closed? (atom false)
        cancel-ref (atom nil)]
    (hk-gen/->sse-response
     request
     (sse-options request
                  {hk-gen/on-open
                   (fn [sse]
                     (when show-loading?
                       (try
                         (d*/patch-elements! sse (str (h/html (loading-panel account-id variant setup-ref origin)))
                                             {d*/patch-mode d*/pm-replace})
                         (catch Exception _ nil)))
                     (let [deliver! (fn [view]
                                      (future
                                        (when (compare-and-set! closed? false true)
                                          (try
                                            (let [[signals panel]
                                                  (render-terminal-view ctx member account-id setup-ref view variant origin)]
                                              (d*/patch-signals! sse (json/generate-string signals))
                                              (d*/patch-elements! sse (str (h/html panel))
                                                                  {d*/patch-mode d*/pm-replace})
                                              (d*/close-sse! sse))
                                            (catch Exception _ nil)))))
                           cancel (setup/subscribe! reg member account-id setup-ref deliver!)]
                       (if cancel
                         (do (reset! cancel-ref cancel)
                             (when @closed? (cancel)))
                         (deliver! {:state "failed" :failure "not_found"}))))

                   hk-gen/on-close
                   (fn [_sse _status]
                     (reset! closed? true)
                     (when-let [cancel @cancel-ref]
                       (cancel)))}))))

(defn- handle-get [{:keys [ctx assets]} {:keys [actor member admin? query-string] :as request} account-id]
  (try
    (cond
      (not (google/id? "acct_" account-id))
      (text-response 404 "not_found" "Not found")

      (not (configured? ctx))
      (text-response 404 "not_found" "Not found")

      :else
      (if-let [account (read-account ctx member account-id)]
        (let [variant (return-variant query-string)
              origin (broker-origin ctx)
              auto-discover? (and (some? (get-in ctx [:connectors :discovery]))
                                  (some? (get-in ctx [:connectors :setup-registry])))]
          (html-response request
                         (shell-document {:assets         assets
                                          :account        account
                                          :actor          actor
                                          :admin?         admin?
                                          :variant        variant
                                          :origin         origin
                                          :auto-discover? auto-discover?})))
        (text-response 404 "not_found" "Not found")))
    (catch Exception e
      (log-error! "page" (or (some-> (ex-data e) :type name)
                             (.getSimpleName (class e))))
      (text-response 503 "unavailable" "Service unavailable"))))

(defn- handle-stream [{:keys [ctx]} {:keys [member query-string] :as request} account-id]
  (try
    (cond
      (not (google/id? "acct_" account-id))
      (text-response 404 "not_found" "Not found")

      (not (configured? ctx))
      (text-response 404 "not_found" "Not found")

      :else
      (let [variant (return-variant query-string)
            origin (broker-origin ctx)
            [stp-status stp] (post-setup-ref request)]
        (cond
          (= :malformed stp-status)
          (text-response 400 "malformed" "Bad request")

          :else
          (if-let [account (read-account ctx member account-id)]
            (let [reg (get-in ctx [:connectors :setup-registry])
                  starter (get-in ctx [:connectors :discovery])]
              (if (= :ok stp-status)
                (if-let [session-view (and reg (string? stp) (re-matches setup-id-re stp)
                                           (setup/session reg member account-id stp))]
                  (subscribe-sse-response ctx request member account-id stp variant origin
                                          (= "open" (:state session-view)))
                  (text-response 404 "not_found" "Not found"))
                (cond
                  (= "reconnect_required" (:state account))
                  (terminal-sse-response request
                                         {"state" "failed" "reason" "reconnect_required"}
                                         (reconnect-panel account-id variant origin))

                  (not (and reg starter))
                  (terminal-sse-response request
                                         {"state" "failed" "reason" "swamp_unavailable"}
                                         (failure-panel account-id "swamp_unavailable"
                                                        (discovery-error-messages "swamp_unavailable")
                                                        variant origin false))

                  :else
                  (let [{:keys [error] new-stp :setup} (discovery/start! starter member account-id)]
                    (cond
                      (= "not_found" error)
                      (text-response 404 "not_found" "Not found")

                      error
                      (terminal-sse-response request
                                             {"state" "failed" "reason" error}
                                             (failure-panel account-id error
                                                            (get discovery-error-messages error
                                                                 "Calendar discovery failed. Try again.")
                                                            variant origin true))

                      :else
                      (subscribe-sse-response ctx request member account-id new-stp variant origin true))))))
            (text-response 404 "not_found" "Not found")))))
    (catch Exception e
      (log-error! "stream" (or (some-> (ex-data e) :type name)
                               (.getSimpleName (class e))))
      (text-response 503 "unavailable" "Service unavailable"))))

(defn handle-page
  "Handles `GET` and `POST` for `/accounts/google/<accountId>/calendar`.
  `app` must supply `:ctx` and `:assets`."
  [app {:keys [request-method uri] :as request}]
  (if-let [account-id (picker-path? uri)]
    (case request-method
      :get (handle-get app request account-id)
      :post (handle-stream app request account-id)
      (text-response 405 "method" "Method not allowed"))
    (text-response 404 "not_found" "Not found")))

;; Save action: POST /accounts/action/google-calendars

(defn- normalize-json-selections [raw]
  (when (sequential? raw)
    (mapv (fn [entry]
            (if (and (map? entry)
                     (= #{"calendarId" "access"} (set (keys entry)))
                     (string? (entry "calendarId"))
                     (string? (entry "access")))
              {:calendar-id (entry "calendarId")
               :access      (entry "access")}
              {:calendar-id nil
               :access      nil}))
          raw)))

(defn- parse-json-action [raw-bytes]
  (let [text (decode-utf8-bytes raw-bytes)
        m (when text (parse-json-object text))]
    (when-not m
      (throw (ex-info "Invalid JSON body." {:type ::bad-request})))
    (let [account-id (get m "accountId")
          form-account-id (get m "formAccountId")
          setup-ref (get m "setup")
          revision (get m "revision")
          ret (get m "return")]
      (when-not (and (string? account-id) (not (str/blank? account-id)))
        (throw (ex-info "Missing accountId." {:type ::bad-request})))
      (when (and (some? form-account-id) (not (string? form-account-id)))
        (throw (ex-info "Invalid formAccountId." {:type ::bad-request})))
      (when (and (some? setup-ref) (not (string? setup-ref)))
        (throw (ex-info "Invalid setup." {:type ::bad-request})))
      {:account-id      account-id
       :form-account-id form-account-id
       :setup           setup-ref
       :revision        (when (string? revision) revision)
       :variant         (when (contains? return-packages ret) ret)
       :selections      (when (contains? m "selections")
                          (normalize-json-selections (get m "selections")))})))

(defn- single-form-value [by-key k]
  (let [vs (get by-key k)]
    (case (count vs)
      0 [:absent nil]
      1 [:ok (first vs)]
      [:repeated nil])))

(defn- parse-form-action [raw-bytes]
  (let [pairs (parse-query-pairs (String. ^bytes raw-bytes StandardCharsets/ISO_8859_1))
        by-key (reduce (fn [acc [k v]] (update acc k (fnil conj []) v)) {} pairs)
        [acct-st acct] (single-form-value by-key "accountId")
        [form-st form-acct] (single-form-value by-key "formAccountId")
        [stp-st stp] (single-form-value by-key "setup")
        [rev-st rev] (single-form-value by-key "revision")
        [ret-st ret] (single-form-value by-key "return")
        selections (reduce (fn [acc [k v]]
                             (cond
                               (str/starts-with? k "access[")
                               (if-let [[_ cid] (re-matches access-key-re k)]
                                 (conj acc {:calendar-id cid :access v})
                                 (conj acc {:calendar-id nil :access nil}))
                               :else acc))
                           []
                           pairs)]
    (when (or (not= :ok acct-st) (str/blank? acct)
              (= :repeated form-st) (= :repeated stp-st) (= :repeated rev-st))
      (throw (ex-info "Invalid form body." {:type ::bad-request})))
    {:account-id      acct
     :form-account-id (when (= :ok form-st) form-acct)
     :setup           (when (= :ok stp-st) stp)
     :revision        (when (= :ok rev-st) rev)
     :variant         (when (and (= :ok ret-st) (contains? return-packages ret)) ret)
     :selections      selections}))

(defn- parse-action-body [request]
  (let [ct (media-type (get-in request [:headers "content-type"]))
        raw-bytes (read-body-bytes (:body request))]
    (cond
      (= "application/json" ct) (parse-json-action raw-bytes)
      (= "application/x-www-form-urlencoded" ct) (parse-form-action raw-bytes)
      :else (throw (ex-info "Unsupported content type." {:type ::bad-request})))))

(defn- action-sse-response [request & {:keys [replace-el feedback-el]}]
  (hk-gen/->sse-response
   request
   (sse-options request
                {hk-gen/on-open (fn [sse]
                                  (try
                                    (when feedback-el
                                      (d*/patch-elements! sse (str (h/html feedback-el))
                                                          {d*/patch-mode d*/pm-replace}))
                                    (when replace-el
                                      (d*/patch-elements! sse (str (h/html replace-el))
                                                          {d*/patch-mode d*/pm-replace}))
                                    (d*/close-sse! sse)
                                    (catch Exception _ nil)))})))

(defn- save-rejection-response [request outcome]
  (let [msg (get save-error-messages outcome "Could not save calendar selections.")]
    (action-sse-response request :feedback-el (picker-feedback outcome msg :error))))

(defn- submit-select! [ctx cmd]
  (let [store (:store ctx)
        wait-ms (.toMillis ^Duration (or (:picker-write-wait ctx) default-write-wait))
        answer (deref (store/submit! store cmd) wait-ms ::unconfirmed)]
    (cond
      (= ::unconfirmed answer) {:outcome "unavailable"}
      (:error answer) (do (log-error! "save" (.getSimpleName (class (:error answer))))
                          {:outcome "unavailable"})
      :else (:result answer))))

(defn handle-action
  "Handles `POST /accounts/action/google-calendars` for authenticated
  requests. Reads parameters from the request body only."
  [{:keys [ctx]} {:keys [request-method actor member] :as request}]
  (if (not= :post request-method)
    (text-response 404 "not_found" "Not found")
    (try
      (let [{:keys [account-id form-account-id setup revision variant selections]}
            (parse-action-body request)]
        (cond
          (and (some? form-account-id) (not= form-account-id account-id))
          (text-response 404 "not_found" "Not found")

          (not (google/id? "acct_" account-id))
          (text-response 404 "not_found" "Not found")

          (not (configured? ctx))
          (text-response 404 "not_found" "Not found")

          :else
          (let [account (read-account ctx member account-id)
                reg (get-in ctx [:connectors :setup-registry])]
            (cond
              (nil? account)
              (text-response 404 "not_found" "Not found")

              (nil? reg)
              (cond
                (= "reconnect_required" (:state account))
                (save-rejection-response request "reconnect_required")

                (not= (:revision account) revision)
                (save-rejection-response request "stale_form")

                :else
                (save-rejection-response request "unavailable"))

              :else
              (let [{:keys [resolve unlock!]} (setup/selection-gate reg member account-id setup)
                    {:keys [outcome selected]}
                    (submit-select! ctx {:command         :google/select
                                         :actor           actor
                                         :member          member
                                         :account-id      account-id
                                         :revision        revision
                                         :selections      selections
                                         :session-resolve resolve
                                         :session-unlock! unlock!
                                         :on-complete     (fn [_] (unlock!))})]
                (case outcome
                  "not_found" (text-response 404 "not_found" "Not found")
                  "saved" (let [updated (or (try (read-account ctx member account-id) (catch Exception _ nil))
                                            account)
                                origin (broker-origin ctx)]
                            (action-sse-response request
                                                 :replace-el (saved-panel updated selected variant origin)))
                  (save-rejection-response request outcome)))))))
      (catch clojure.lang.ExceptionInfo e
        (if (= ::bad-request (:type (ex-data e)))
          (text-response 400 "malformed" "Bad request")
          (do (log-error! "action" (or (some-> (ex-data e) :type name)
                                       (.getSimpleName (class e))))
              (text-response 503 "unavailable" "Service unavailable"))))
      (catch Exception e
        (log-error! "action" (.getSimpleName (class e)))
        (text-response 503 "unavailable" "Service unavailable")))))

(defn handle
  "Dispatches picker page, discovery SSE stream, and selection save
  action requests. Returns nil when `(:uri request)` is not a picker
  route."
  [app {:keys [uri] :as request}]
  (cond
    (= action-path uri) (handle-action app request)
    (picker-path? uri) (handle-page app request)
    :else nil))

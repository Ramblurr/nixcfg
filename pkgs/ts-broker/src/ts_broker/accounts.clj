(ns ts-broker.accounts
  "Member pages, OAuth callback, and non-picker account actions of the
  broker UI (`broker-accounts-ui/1` and `connectors-discovery/1`).

  Every household member reaches `/`, `/accounts`, `/accounts/google`,
  their own `/accounts/google/<accountId>`, and `/oauth/google/callback`,
  seeing only their own links and pending revocations. Only admins see the
  link to Administration. Google consent stays off unless explicitly
  enabled in runtime options. A failed Google OAuth startup is surfaced as
  an outage rather than an empty or disconnected account list."
  (:require
   [clojure.string :as str]
   [ts-broker.actions :as actions]
   [ts-broker.connections :as connections]
   [ts-broker.connectors :as connectors]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.google :as google]
   [ts-broker.lib :as lib]
   [ts-broker.store :as store])
  (:import
   [java.net URLDecoder URLEncoder]
   [java.time Duration]))

(def oauth-cookie-name
  "Host-only cookie that binds an in-flight Google OAuth flow to the browser."
  "__Host-ward-oauth")

(def ^:private read-wait
  (Duration/ofSeconds 2))

(def ^:private write-wait-ms 10000)

(def ^:private origin-re
  #"https://[a-z0-9](?:[a-z0-9.-]*[a-z0-9])?")

(def ^:private return-packages
  {"live" "com.outskirtslabs.mycroft"
   "dev"  "com.outskirtslabs.mycroft.dev"})

(def notices
  "Fixed notice enum rendered as static text on account pages. Unknown
  notice parameters are ignored."
  {"linked"                 {:kind :ok    :text "Google account connected. Choose which calendars Mycroft may access."}
   "reconnected"            {:kind :ok    :text "Google account reconnected."}
   "already_linked"         {:kind :info  :text "That Google account is already connected."}
   "kept_for_others"        {:kind :ok    :text "Account disconnected. Google access remains active for other connected links."}
   "revoked"                {:kind :ok    :text "Account disconnected and Google access revoked."}
   "revocation_pending"     {:kind :warn  :text "Google access revocation is still pending. Retry revocation below before connecting that Google account again."}
   "disconnect_unconfirmed" {:kind :warn  :text "We couldn't confirm disconnecting that account. Check your linked accounts and pending revocations below before trying again."}
   "flow_unknown"           {:kind :error :text "That sign-in session was not found. Start again from your accounts page."}
   "flow_foreign"           {:kind :error :text "That sign-in session belongs to a different browser or member. Start again from this browser."}
   "flow_used"              {:kind :warn  :text "That sign-in callback was already used."}
   "flow_expired"           {:kind :error :text "That sign-in session expired. Try connecting again."}
   "consent_denied"         {:kind :info  :text "Google sign-in was cancelled. No changes were made."}
   "consent_failed"         {:kind :error :text "Google sign-in could not be completed. Try again."}
   "exchange_failed"        {:kind :error :text "Could not complete sign-in with Google. Try again."}
   "identity_invalid"       {:kind :error :text "Could not verify the Google account identity. Try again."}
   "insufficient_scope"     {:kind :error :text "Required Google Calendar permissions were not granted. Try again and allow Calendar access."}
   "not_found"              {:kind :error :text "That Google account link was not found."}
   "wrong_account"          {:kind :error :text "You signed into a different Google account than the one being reconnected. Choose the same Google account and try again."}
   "no_refresh_token"       {:kind :error :text "Google did not grant offline access. Try connecting again and approve the consent prompt."}
   "consent_unconfirmed"    {:kind :warn  :text "We couldn't confirm the connection. Check your accounts before trying again."}})

;; Runtime state and origin helpers

(defn- google-state
  "Returns the Google connector runtime state from [[connectors/google-state]]
  (`:running`, `:failed`, or `:disabled`), failing closed to `:failed` when
  the connectors handoff is malformed or inconsistent."
  [ctx]
  (try
    (connectors/google-state ctx)
    (catch clojure.lang.ExceptionInfo e
      (if (= ::connectors/config (:type (ex-data e)))
        :failed
        (throw e)))))

(defn consent-enabled?
  "Returns true only when Google OAuth is running and the consent feature
  flag is explicitly enabled."
  [ctx]
  (and (= :running (google-state ctx))
       (true? (get-in ctx [:connectors :consent-enabled?]))
       (true? (get-in ctx [:connectors :coordinator :consent?]))))

(defn picker-state
  "Returns calendar picker availability for `ctx`: `:available` when
  Google OAuth and picker discovery dependencies are running, `:failed`
  when Google OAuth or a picker dependency failed startup (or the handoff
  is malformed), or `:disabled` when Google OAuth or calendar discovery
  is not configured."
  [ctx]
  (case (google-state ctx)
    :failed :failed
    :disabled :disabled
    :running
    (let [{:keys [setup-registry discovery status]} (:connectors ctx)
          setup-st (get-in status [:setup :state])
          disc-st (get-in status [:discovery :state])
          auth-st (get-in status [:authorize :state])]
      (cond
        (or (= :failed setup-st)
            (= :failed disc-st)
            (= :failed auth-st)
            (and (= :running setup-st) (nil? setup-registry))
            (and (= :running disc-st) (nil? discovery)))
        :failed

        (and (some? setup-registry)
             (some? discovery)
             (not= :disabled setup-st)
             (not= :disabled disc-st))
        :available

        :else
        :disabled))))

(defn valid-origin?
  "Returns true when `origin` is a plain HTTPS origin with no port or path."
  [origin]
  (boolean (and (string? origin)
                (re-matches origin-re origin)
                (not (str/includes? origin "..")))))

(defn broker-origin
  "Returns the configured broker HTTPS origin from `ctx`, or nil."
  [ctx]
  (let [redirect-uri (get-in ctx [:connectors :coordinator :oauth :redirect-uri])
        from-oauth (when (and (string? redirect-uri)
                              (str/ends-with? redirect-uri "/oauth/google/callback"))
                     (subs redirect-uri 0 (- (count redirect-uri) (count "/oauth/google/callback"))))
        candidate (or from-oauth (:google-origin ctx))]
    (when (valid-origin? candidate)
      candidate)))

;; Return to Mycroft

(defn parse-return-variant
  "Returns `\"live\"` or `\"dev\"` when query string `query` has exactly
  one `return` parameter matching an allowlisted Mycroft package variant,
  else nil."
  [query]
  (when (and (string? query) (not (str/blank? query)))
    (try
      (let [pairs (vec (for [pair (str/split query #"&")
                             :when (seq pair)
                             :let [[k v] (str/split pair #"=" 2)]]
                         [(URLDecoder/decode k "UTF-8") (URLDecoder/decode (or v "") "UTF-8")]))
            variants (keep (fn [[k v]] (when (= "return" k) v)) pairs)]
        (when (= 1 (count variants))
          (let [v (first variants)]
            (when (contains? return-packages v)
              v))))
      (catch IllegalArgumentException _ nil))))

(defn return-link
  "Returns the Android Intent URI for Return to Mycroft given broker
  `origin` and raw `query` string, or nil when `origin` is absent or
  `query` names no single allowlisted variant."
  [origin query]
  (when (valid-origin? origin)
    (when-let [variant (parse-return-variant query)]
      (str "intent://connectors#Intent;scheme=mycroft;package=" (return-packages variant)
           ";S.browser_fallback_url="
           (URLEncoder/encode (str origin "/accounts") "UTF-8")
           ";end"))))

(defn- request-return-variant [request]
  (or (let [v (:return-variant request)]
        (when (contains? return-packages v) v))
      (parse-return-variant (:query-string request))))

(defn- account-href
  "Returns `path` with optional `query` map and the allowlisted `return`
  variant from `request` preserved."
  ([request path] (account-href request path nil))
  ([request path query]
   (let [variant (request-return-variant request)
         params (cond-> (or query {})
                  variant (assoc :return variant))]
     (lib/href path params))))

(defn- with-return [path variant]
  (cond-> path
    (contains? return-packages variant)
    (str (if (str/includes? path "?") "&" "?") "return=" variant)))

;; Cookie and parameter helpers

(defn parse-cookie
  "Returns the value of `cookie-name` from `request`'s `Cookie` header, or
  nil when absent or repeated."
  [request cookie-name]
  (let [raw (get-in request [:headers "cookie"])
        header (cond
                 (string? raw) raw
                 (sequential? raw) (str/join "; " raw)
                 :else nil)]
    (when (and header (not (str/blank? header)))
      (let [matches (keep (fn [part]
                            (let [[k v] (str/split (str/trim part) #"=" 2)]
                              (when (and (= cookie-name (str/trim k)) (some? v))
                                (str/trim v))))
                          (str/split header #";"))]
        (when (= 1 (count matches))
          (first matches))))))

(defn- oauth-cookie-header
  "Returns the `Set-Cookie` header value for `__Host-ward-oauth`."
  [value max-age]
  (str oauth-cookie-name "=" value "; Max-Age=" max-age "; Path=/; Secure; HttpOnly; SameSite=Lax"))

(defn- clear-oauth-cookie-header []
  (oauth-cookie-header "" 0))

(defn- body-string
  "Returns string parameter `k` from JSON body or form params of `request`,
  or nil when absent. Returns `::invalid` when present as a non-string JSON
  value."
  [{:keys [json-body params]} k]
  (if (some? json-body)
    (let [v (get json-body (name k))]
      (cond
        (nil? v) nil
        (string? v) v
        :else ::invalid))
    (first (get params k))))

(defn- body-return-variant [request]
  (let [v (body-string request :return)]
    (cond
      (nil? v) nil
      (= ::invalid v) ::invalid
      (str/blank? v) nil
      (contains? return-packages v) v
      :else ::invalid)))

;; Safe store reads for pages

(defn- safe-read [ctx f]
  (if-let [st (:store ctx)]
    (try
      {:ok (store/read st read-wait f)}
      (catch Exception _
        {:error :unavailable}))
    {:error :unavailable}))

;; Shared UI building blocks

(def ^:private state-labels
  {"connected"          {:text "Connected"          :class "pill connected"}
   "disabled"           {:text "Disabled"           :class "pill disabled"}
   "reconnect_required" {:text "Reconnect required" :class "pill reconnect"}
   "available"          {:text "Available"          :class "pill available"}})

(def ^:private access-labels
  {"edit"        "Edit"
   "read"        "Read only"
   "off"         "Off"
   "unavailable" "Unavailable until reconnected"})

(def ^:private role-labels
  {"owner"          "Owner"
   "writer"         "Writer"
   "reader"         "Reader"
   "freeBusyReader" "Free/busy only"})

(defn- state-pill [state]
  (let [{:keys [text class]} (get state-labels state {:text "Unknown" :class "pill"})]
    [:span {:class class} text]))

(defn- notice-banner [request]
  (when-let [code (lib/param request :notice)]
    (when-let [{:keys [kind text]} (get notices code)]
      [:div {:class (str "message " (name kind))
             :role  (if (= :error kind) "alert" "status")}
       [:p text]])))

(defn- outage-banner
  ([request detail]
   (outage-banner request "Google Calendar is temporarily unavailable." detail))
  ([request heading detail]
   [:div.message.error {:role "alert"}
    [:p [:strong heading]]
    [:p detail]
    [:p.actions
     [:a.button {:href (account-href request (:uri request))} "Try again"]]]))

(defn- layout
  "Shared shell content layout for member account pages."
  [ctx request title & body]
  (let [{:keys [actor admin? uri]} request
        ret (return-link (broker-origin ctx) (:query-string request))
        in-google? (or (= "/accounts/google" uri) (str/starts-with? (str uri) "/accounts/google/"))]
    [:main#morph
     [:header
      [:nav {:aria-label "Account"}
       [:a {:href         (account-href request "/accounts")
            :aria-current (when (#{"/" "/accounts"} uri) "page")}
        "Accounts"]
       [:a {:href         (account-href request "/accounts/google")
            :aria-current (when in-google? "page")}
        "Google"]
       (when admin?
         [:a {:href "/admin"} "Administration"])]
      [:div.actions
       (when ret
         [:a.return-link {:href ret} "Return to Mycroft"])
       [:span.muted "Signed in as " actor]]]
     [:h1 title]
     (notice-banner request)
     body]))

(defn- account-title [label]
  (if (str/blank? label) "Unnamed Google account" label))

(defn- connect-payload [intent account-id return-variant]
  (cond-> {:intent intent}
    account-id (assoc :accountId account-id)
    return-variant (assoc :return return-variant)))

;; Member pages

(defn- connector-action-label [state]
  (case state
    "connected"          "Manage"
    "reconnect_required" "Reconnect"
    "disabled"           "Enable"
    "Connect"))

(defn- connector-summary [accounts pending]
  (let [n (count accounts)
        counts (frequencies (map :state accounts))
        parts (cond-> []
                (zero? n) (conj "No accounts linked")
                (pos? (get counts "connected" 0)) (conj (str (get counts "connected") " connected"))
                (pos? (get counts "disabled" 0)) (conj (str (get counts "disabled") " disabled"))
                (pos? (get counts "reconnect_required" 0)) (conj (str (get counts "reconnect_required") " needs reconnect"))
                (pos? (count pending)) (conj (str (count pending) " pending revocation")))]
    (str/join ", " parts)))

(defn- accounts-overview [ctx request]
  (let [rt-state (google-state ctx)
        member (:member request)
        {:keys [name description path]} connectors/google-calendar]
    (layout ctx request "Accounts"
            (case rt-state
              :failed
              (outage-banner request
                             "The Google OAuth configuration could not be loaded. Your existing connections were not removed.")

              :disabled
              [:table
               [:caption.visually-hidden "Available connectors"]
               [:thead [:tr [:th {:scope "col"} "Connector"] [:th {:scope "col"} "Description"] [:th {:scope "col"} "Status"]]]
               [:tbody
                [:tr
                 [:td [:a {:href (account-href request path)} name]]
                 [:td description]
                 [:td [:span.muted "Not configured"]]]]]

              :running
              (let [res (safe-read ctx (juxt #(connections/member-accounts % member)
                                             #(connections/pending-revocations % member)))]
                (if (:error res)
                  (outage-banner request "Could not load your connected accounts right now.")
                  (let [[accounts pending] (:ok res)
                        c-state (connectors/connector-state accounts)
                        href (account-href request path)]
                    [:table
                     [:caption.visually-hidden "Your connected services"]
                     [:thead [:tr
                              [:th {:scope "col"} "Connector"]
                              [:th {:scope "col"} "Description"]
                              [:th {:scope "col"} "Status"]
                              [:th {:scope "col"} "Accounts"]
                              [:th {:scope "col"} "Action"]]]
                     [:tbody
                      [:tr
                       [:td [:a {:href href} name]]
                       [:td description]
                       [:td (state-pill c-state)]
                       [:td (connector-summary accounts pending)]
                       [:td [:a.button {:href href} (connector-action-label c-state)]]]]])))))))

(lib/defview home-page
  "Renders the member's Accounts as the home page."
  {:path "/" :title "Accounts"}
  [ctx request]
  (accounts-overview ctx request))

(lib/defview accounts-page
  "Renders the connectors the member can manage."
  {:path "/accounts" :title "Accounts"}
  [ctx request]
  (accounts-overview ctx request))

(defn- google-account-card [ctx request picker-available? {:keys [account-id label state]}]
  (let [title (account-title label)
        detail-href (account-href request (str "/accounts/google/" account-id))
        picker-href (account-href request (str "/accounts/google/" account-id "/calendar"))
        ret (request-return-variant request)]
    [:article.account-card
     [:div.account-meta
      [:div.account-title title]
      [:div.actions
       (state-pill state)
       [:code.muted account-id]]]
     [:div.actions
      [:a.button {:href detail-href} "Manage" [:span.visually-hidden (str " " title " (" account-id ")")]]
      (when (and picker-available? (not= "reconnect_required" state))
        [:a.button {:href picker-href} "Choose calendars" [:span.visually-hidden (str " for " title " (" account-id ")")]])
      (when (and (= "reconnect_required" state) (consent-enabled? ctx))
        [:button {:type               "button"
                  :data-indicator     "_connecting"
                  :data-attr:disabled "$_connecting"
                  :data-on:click      (lib/post "/accounts/action/google-connect"
                                                (connect-payload "reconnect" account-id ret))}
         "Reconnect" [:span.visually-hidden (str " " title " (" account-id ")")]])]]))

(defn- pending-revocation-card [ctx {:keys [retry-ref label attempts]}]
  (let [title (if (str/blank? label) "Disconnected Google account" label)
        running? (and (= :running (google-state ctx))
                      (some? (get-in ctx [:connectors :coordinator])))]
    [:article.account-card
     [:div.account-meta
      [:div.account-title title]
      [:div.actions
       [:span.pill.reconnect "Revocation pending"]
       [:code.muted retry-ref]
       (when (pos? (long (or attempts 0)))
         [:small.muted (str attempts (if (= 1 attempts) " attempt" " attempts"))])]]
     [:div.actions
      (if running?
        [:button.warn {:type               "button"
                       :data-indicator     "_retrying"
                       :data-attr:disabled "$_retrying"
                       :data-on:click      (lib/post "/accounts/action/google-revocation-retry"
                                                     {:retryRef retry-ref})}
         "Retry revocation" [:span.visually-hidden (str " for " title " (" retry-ref ")")]]
        [:span.muted "Retry unavailable"])]]))

(lib/defview google-page
  "Renders the member's linked Google accounts and pending revocations."
  {:path "/accounts/google" :title "Google accounts"}
  [ctx request]
  (let [rt-state (google-state ctx)
        picker-st (picker-state ctx)
        member (:member request)
        ret (request-return-variant request)]
    (layout ctx request "Google accounts"
            (if (= :failed rt-state)
              (outage-banner request
                             "The Google OAuth configuration could not be loaded. Your existing connections were not removed.")
              (let [res (safe-read ctx (juxt #(connections/member-accounts % member)
                                             #(connections/pending-revocations % member)))]
                (if (:error res)
                  (outage-banner request "Could not load your Google accounts right now.")
                  (let [[accounts pending] (:ok res)]
                    (list
                     (when (= :failed picker-st)
                       (outage-banner request
                                      "Calendar selection is temporarily unavailable."
                                      "Calendar discovery is not available right now. Existing calendar selections were not changed, and account management stays available."))
                     [:section
                      [:h2 "Linked accounts"]
                      (if (seq accounts)
                        [:div.account-list
                         (for [a accounts]
                           (google-account-card ctx request (= :available picker-st) a))]
                        [:p "No Google account is linked."])
                      (if (consent-enabled? ctx)
                        [:div.actions
                         [:button {:type               "button"
                                   :data-indicator     "_connecting"
                                   :data-attr:disabled "$_connecting"
                                   :data-on:click      (lib/post "/accounts/action/google-connect"
                                                                 (connect-payload "add" nil ret))}
                          (if (seq accounts) "Add another Google account" "Add Google account")]]
                        [:p.muted "Connecting Google accounts is not available yet."])]
                     (when (seq pending)
                       [:section
                        [:h2 "Pending revocations"]
                        [:p.muted "These disconnected Google accounts still need upstream access revoked before they can be connected again."]
                        [:div.account-list
                         (for [p pending]
                           (pending-revocation-card ctx p))]])))))))))

(defn label-form
  "Returns the account label edit form for `account-id` with current
  `label`, plus optional feedback `messages` of `kind`."
  ([account-id label] (label-form account-id label nil :ok))
  ([account-id label messages kind]
   [:form#label-form.stack
    {:method                  "post"
     :action                  "/accounts/action/google-label"
     :data-ignore-morph       true
     :data-indicator          "_savingLabel"
     :data-on:submit__prevent (lib/form-post "/accounts/action/google-label")}
    [:input {:type "hidden" :name "accountId" :value account-id}]
    [:label {:for "account-label"} "Label"]
    [:small#account-label-hint.muted "Optional name shown in Mycroft and the broker (1 to 128 characters). Leave blank to clear."]
    [:input {:id               "account-label"
             :name             "label"
             :type             "text"
             :maxlength        128
             :value            (or label "")
             :aria-describedby "account-label-hint"
             :enterkeyhint     "done"}]
    (actions/feedback "label-feedback" messages kind)
    [:div.actions
     [:button {:type "submit" :data-attr:disabled "$_savingLabel"} "Save label"]]]))

(defn- disconnect-dialog [account-id label ret]
  (let [title (account-title label)]
    [:dialog#disconnect-dialog {:aria-labelledby    "disconnect-dialog-title"
                                :data-preserve-attr "open"}
     [:h2#disconnect-dialog-title "Disconnect Google account?"]
     [:p "You are disconnecting " [:strong title] " (" [:code account-id] ")."]
     [:p.muted "This immediately removes this link and its calendar selections. If no other household link uses this Google account, Google access will be revoked."]
     [:form.stack {:method                  "post"
                   :action                  "/accounts/action/google-disconnect"
                   :data-indicator          "_disconnecting"
                   :data-on:submit__prevent (lib/form-post "/accounts/action/google-disconnect")}
      [:input {:type "hidden" :name "accountId" :value account-id}]
      [:input {:type "hidden" :name "confirm" :value account-id}]
      (when ret
        [:input {:type "hidden" :name "return" :value ret}])
      (actions/feedback "disconnect-feedback" nil)
      [:div.actions
       [:button {:type          "button"
                 :autofocus     true
                 :data-on:click "el.closest('dialog').close()"}
        "Cancel"]
       [:button.danger {:type               "submit"
                        :data-attr:disabled "$_disconnecting"
                        :data-preserve-attr "disabled"}
        "Disconnect account"]]]]))

(defn- effective-selection-access [state ceiling credential-ceiling {:keys [access access-role]}]
  (if (= "reconnect_required" state)
    "unavailable"
    (let [role-cap (case access-role
                     ("owner" "writer") "edit"
                     "reader" "read"
                     "off")]
      (google/lower-access access ceiling credential-ceiling role-cap))))

(defn account-page
  "Renders one member link at `/accounts/google/<accountId>`."
  [ctx {:keys [member account-id] :as request}]
  (let [rt-state (google-state ctx)
        picker-st (picker-state ctx)
        ret (request-return-variant request)
        list-href (account-href request "/accounts/google")
        res (safe-read ctx #(connections/account % member account-id))]
    (cond
      (:error res)
      (layout ctx request "Google account"
              [:p [:a {:href list-href} "Back to Google accounts"]]
              (outage-banner request "Could not load this Google account right now."))

      (nil? (:ok res))
      (layout ctx request "Google account"
              [:p "This Google account link is no longer connected."]
              [:p [:a.button {:href list-href} "Back to Google accounts"]])

      :else
      (let [{:keys [label state ceiling credential-ceiling selections]} (:ok res)
            title (account-title label)
            derived-state (google/link-state {:state state :selected (count selections)})
            reconnect-required? (= "reconnect_required" derived-state)
            picker-href (account-href request (str "/accounts/google/" account-id "/calendar"))]
        (layout ctx request title
                [:p [:a {:href list-href} "Back to Google accounts"]]
                (when (= :failed rt-state)
                  (outage-banner request
                                 "Google OAuth configuration could not be loaded. Calendar selection, reconnecting, and disconnecting are paused until it recovers."))
                [:dl.facts
                 [:dt "Status"] [:dd (state-pill derived-state)]
                 [:dt "Account ID"] [:dd [:code account-id]]
                 [:dt "Link permission"] [:dd (get access-labels ceiling ceiling)]
                 [:dt "Google grant"] [:dd (get access-labels
                                                (if reconnect-required? "unavailable" credential-ceiling)
                                                credential-ceiling)]]
                [:section
                 [:h2 "Account label"]
                 (label-form account-id label)]
                [:section
                 [:h2 "Calendars"]
                 (if (seq selections)
                   [:table
                    [:caption.visually-hidden "Selected calendars for this Google account"]
                    [:thead [:tr
                             [:th {:scope "col"} "Calendar"]
                             [:th {:scope "col"} "Calendar ID"]
                             [:th {:scope "col"} "Access"]
                             [:th {:scope "col"} "Google role"]]]
                    [:tbody
                     (for [{:keys [calendar-id name access-role] :as sel} selections
                           :let [effective (effective-selection-access derived-state ceiling credential-ceiling sel)]]
                       [:tr
                        [:td (or name "Unnamed calendar")]
                        [:td [:code calendar-id]]
                        [:td (get access-labels effective effective)]
                        [:td (get role-labels access-role access-role)]])]]
                   [:p "No calendars are selected. Calendar access is disabled for this account."])
                 (cond
                   reconnect-required?
                   [:p.muted "Calendar access and selection are unavailable until you reconnect this Google account."]

                   (= :available picker-st)
                   (list
                    [:div.actions
                     [:a.button {:href picker-href} "Choose calendars"]]
                    [:p.muted "To disable Calendar access without disconnecting this Google account, open Choose calendars and save with no calendars selected."])

                   (= :failed rt-state)
                   [:p.muted "Calendar selection is temporarily unavailable while Google OAuth is down."]

                   (= :failed picker-st)
                   (outage-banner request
                                  "Calendar selection is temporarily unavailable."
                                  "Calendar discovery is not available right now. Your existing calendar selections were not changed.")

                   :else
                   [:p.muted "Calendar selection is not available yet."])]
                [:section
                 [:h2 "Connection"]
                 (cond
                   (consent-enabled? ctx)
                   [:div.actions
                    [:button {:type               "button"
                              :data-indicator     "_reconnecting"
                              :data-attr:disabled "$_reconnecting"
                              :data-on:click      (lib/post "/accounts/action/google-connect"
                                                            (connect-payload "reconnect" account-id ret))}
                     "Reconnect Google account"]]

                   (= :failed rt-state)
                   [:p.muted "Reconnecting is unavailable while Google OAuth is down."]

                   :else
                   [:p.muted "Reconnecting Google accounts is not available yet."])]
                [:section.panel.danger-zone
                 [:h2 "Disconnect"]
                 [:p "Disconnecting removes this link from your account immediately."]
                 (if (and (= :running rt-state) (some? (get-in ctx [:connectors :coordinator])))
                   (list
                    [:div.actions
                     [:button.danger {:type          "button"
                                      :data-on:click "document.getElementById('disconnect-dialog').showModal()"}
                      "Disconnect Google account"]]
                    (disconnect-dialog account-id label ret))
                   [:p.muted "Disconnecting is unavailable while Google OAuth is not running."])])))))

;; OAuth callback

(defn- parse-callback-query
  "Parses `query-string` for the OAuth callback into single-valued string
  keys (`state`, `code`, `error`). Malformed escapes or repeated keys
  return nil so the callback fails closed."
  [query-string]
  (when (and (string? query-string) (not (str/blank? query-string)))
    (try
      (let [pairs (vec (for [pair (str/split query-string #"&")
                             :when (seq pair)
                             :let [[k v] (str/split pair #"=" 2)]]
                         [(URLDecoder/decode k "UTF-8") (URLDecoder/decode (or v "") "UTF-8")]))
            grouped (reduce (fn [m [k v]] (update m k (fnil conj []) v)) {} pairs)]
        (into {}
              (keep (fn [k]
                      (let [vs (get grouped k)]
                        (when (= 1 (count vs))
                          [k (first vs)]))))
              ["state" "code" "error"]))
      (catch IllegalArgumentException _ nil))))

(defn oauth-callback
  "Handles `GET /oauth/google/callback` and returns a `303` redirect with
  `Cache-Control: no-store`. Consumes the flow atomically via
  [[ts-broker.coordinator/finish-consent!]]."
  [ctx {:keys [member actor query-string] :as request}]
  (let [coord (when (= :running (google-state ctx))
                (get-in ctx [:connectors :coordinator]))
        cookie (parse-cookie request oauth-cookie-name)
        params (or (parse-callback-query query-string) {})
        {:keys [outcome redirect]}
        (if coord
          (coordinator/finish-consent! coord {:member member
                                              :actor  actor
                                              :cookie cookie
                                              :params params})
          {:outcome  "flow_unknown"
           :redirect "/accounts/google?notice=flow_unknown"})
        consumed? (not (#{"flow_unknown" "flow_foreign" "flow_used"} outcome))]
    {:status  303
     :headers (cond-> {"Location"      redirect
                       "Cache-Control" "no-store"}
                consumed? (assoc "Set-Cookie" (clear-oauth-cookie-header)))
     :body    ""}))

;; Account actions

(def ^:private connect-error-messages
  {"consent_disabled" "Connecting Google accounts is not available yet."
   "not_found"        "That Google account was not found."
   "malformed"        "The connection request could not be processed."
   "busy"             "Too many sign-in attempts are already in progress. Finish one or wait before trying again."
   "unavailable"      "Google Calendar is temporarily unavailable. Try again later."})

(defn google-connect
  "Handles `POST /accounts/action/google-connect` for `add` or `reconnect`.
  Sets the `__Host-ward-oauth` cookie and sends a Datastar redirect to
  Google on success."
  [ctx {:keys [member] :as request}]
  (let [rt-state (google-state ctx)
        coord (get-in ctx [:connectors :coordinator])
        intent (body-string request :intent)
        account-id (body-string request :accountId)
        ret (body-return-variant request)]
    (cond
      (= :failed rt-state)
      {:flash {:kind :error :messages ["Google Calendar is temporarily unavailable. Try again later."]}}

      (not (consent-enabled? ctx))
      {:flash {:kind :info :messages ["Connecting Google accounts is not available yet."]}}

      (or (= ::invalid intent) (= ::invalid account-id) (= ::invalid ret))
      {:flash {:kind :error :messages ["The connection request could not be processed."]}}

      :else
      (let [{:keys [location cookie max-age error]}
            (coordinator/start-consent! coord {:member     member
                                               :intent     intent
                                               :account-id account-id
                                               :return     ret})]
        (if error
          {:flash {:kind :error :messages [(get connect-error-messages error "Could not start Google sign-in.")]}}
          {:headers  {"Set-Cookie" (oauth-cookie-header cookie max-age)}
           :redirect location})))))

(defn google-label
  "Handles `POST /accounts/action/google-label` for the caller's link."
  [{:keys [store]} {:keys [actor member account-id] :as request}]
  (let [raw (body-string request :label)]
    (if (= ::invalid raw)
      {:replace (actions/feedback "label-feedback" ["Label must be 1 to 128 characters without control characters."])}
      (let [trimmed (some-> raw str/trim not-empty)
            answer (try
                     (deref (store/submit! store {:command    :google/label
                                                  :actor      actor
                                                  :member     member
                                                  :account-id account-id
                                                  :label      trimmed})
                            write-wait-ms
                            {:error :unconfirmed})
                     (catch Exception _
                       {:error :failed}))
            outcome (get-in answer [:result :outcome])]
        (case outcome
          "saved" {:replace (label-form account-id trimmed
                                        [(if trimmed "Label saved." "Label cleared.")]
                                        :ok)}
          "malformed" {:replace (actions/feedback "label-feedback"
                                                  ["Label must be 1 to 128 characters without control characters."])}
          "not_found" {:replace (actions/feedback "label-feedback"
                                                  ["That Google account was not found."])}
          {:replace (actions/feedback "label-feedback"
                                      ["Could not save the label right now. Try again."])})))))

(defn google-disconnect
  "Handles `POST /accounts/action/google-disconnect` with explicit
  confirmation matching `accountId`."
  [ctx {:keys [actor member account-id] :as request}]
  (let [rt-state (google-state ctx)
        coord (get-in ctx [:connectors :coordinator])
        confirm (body-string request :confirm)
        ret (body-return-variant request)
        safe-ret (when (string? ret) ret)]
    (cond
      (not (and (= :running rt-state) (some? coord)))
      {:replace (actions/feedback "disconnect-feedback"
                                  ["Google Calendar is temporarily unavailable. Reload your accounts before trying again."])}

      (or (= ::invalid confirm) (not= confirm account-id))
      {:replace (actions/feedback "disconnect-feedback"
                                  ["Confirmation is required before disconnecting this Google account."])}

      :else
      (let [{:keys [outcome]}
            (try
              (coordinator/disconnect! coord {:actor      actor
                                              :member     member
                                              :account-id account-id
                                              :confirm    confirm})
              (catch Exception _
                {:outcome "unavailable"}))]
        (case outcome
          ("kept_for_others" "revoked" "revocation_pending")
          {:redirect (with-return (str "/accounts/google?notice=" outcome) safe-ret)}

          "confirmation_required"
          {:replace (actions/feedback "disconnect-feedback"
                                      ["Confirmation is required before disconnecting this Google account."])}

          "not_found"
          {:replace (actions/feedback "disconnect-feedback"
                                      ["That Google account was not found."])}

          {:redirect (with-return "/accounts/google?notice=disconnect_unconfirmed" safe-ret)})))))

(defn google-revocation-retry
  "Handles `POST /accounts/action/google-revocation-retry` for the
  caller's own pending revocation."
  [ctx {:keys [actor member retry-ref]}]
  (let [rt-state (google-state ctx)
        coord (get-in ctx [:connectors :coordinator])]
    (if-not (and (= :running rt-state) (some? coord))
      {:flash {:kind :error :messages ["Google Calendar is temporarily unavailable. Try again later."]}}
      (let [{:keys [outcome]}
            (try
              (coordinator/retry-revocation! coord {:actor     actor
                                                    :member    member
                                                    :retry-ref retry-ref})
              (catch Exception _
                {:outcome "revocation_pending"}))]
        (case outcome
          "revoked"
          {:flash {:kind :ok :messages ["Google access revoked."]}}

          "not_found"
          {:flash {:kind :info :messages ["That pending revocation is no longer active."]}}

          {:flash {:kind :warn :messages ["Revoking access at Google did not finish. Try again later."]}})))))

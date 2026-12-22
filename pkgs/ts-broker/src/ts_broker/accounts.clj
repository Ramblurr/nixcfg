(ns ts-broker.accounts
  "Member pages of the broker UI: the home page and Accounts. Every member
  reaches them and sees only their own accounts. Only admins get the link to
  Administration. See [[ts-broker.lib/defview]] for how they are served."
  (:require
   [ts-broker.lib :as lib]))

(defn- layout [{:keys [actor admin? uri]} title & body]
  [:main#morph
   [:header
    [:nav
     [:a {:href "/accounts" :aria-current (when (#{"/" "/accounts"} uri) "page")} "Accounts"]
     (when admin? [:a {:href "/admin"} "Administration"])]
    [:span.muted "Signed in as " actor]]
   [:h1 title]
   body])

(defn- accounts [request]
  (layout request "Accounts"
          [:table
           [:thead [:tr [:th "Connector"] [:th "Description"]]]
           [:tbody
            [:tr
             [:td [:a {:href "/accounts/google"} "Google Calendar"]]
             [:td "Read and edit selected calendars"]]]]))

(lib/defview home-page
  "Renders the member's Accounts as the home page."
  {:path "/" :title "Accounts"}
  [_ request]
  (accounts request))

(lib/defview accounts-page
  "Renders the connectors the member can manage."
  {:path "/accounts" :title "Accounts"}
  [_ request]
  (accounts request))

(lib/defview google-page
  "Renders the member's Google accounts."
  {:path "/accounts/google" :title "Google accounts"}
  [_ request]
  (layout request "Google accounts"
          [:p "No Google account is linked."]
          [:p.muted "Connecting Google accounts is not available yet."]))

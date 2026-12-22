(ns ts-broker.lib-test
  (:require
   [clojure.test :refer [deftest is]]
   [ts-broker.actions]
   [ts-broker.lib :as lib]
   [ts-broker.pages]))

(lib/defaction approval [_ _])

(lib/defview home {:path "/admin" :title "Home"} [_ _])

(deftest refuses-two-definitions-of-one-route
  (is (= {:pages ["/admin"] :actions ["/admin/action/approval"]}
         (update-vals (lib/routes 'ts-broker.lib-test) (comp vec keys))))
  (let [e (try (lib/routes 'ts-broker.pages 'ts-broker.actions 'ts-broker.lib-test)
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= (str "Two definitions share a route: /admin (ts-broker.pages/approvals-page, ts-broker.lib-test/home),"
                " /admin/action/approval (ts-broker.actions/approval, ts-broker.lib-test/approval).")
           (ex-message e)))))

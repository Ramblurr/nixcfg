(ns ts-broker.oauth-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [org.httpkit.server :as server]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.oauth :as oauth])
  (:import
   [java.time Duration Instant]))

(defn- start-server [handler]
  (let [srv (server/run-server handler {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        base (str "http://127.0.0.1:" (server/server-port srv))]
    {:server    srv
     :endpoints {:token (str base "/token") :revoke (str base "/revoke") :certs (str base "/certs")}
     :stop!     #(some-> (server/server-stop! srv {:timeout 1000}) deref)}))

(defn- elapsed-ms [t0]
  (/ (- (System/nanoTime) t0) 1e6))

(deftest slow-response-body-times-out-within-request-timeout
  (let [secret-val "GOCSPX-SLOW-BODY-SECRET-SENTINEL"
        refresh-val "fake-refresh-slow-body-sentinel"
        code-val "fake-code-slow-body-sentinel"
        stalled (start-server
                 (fn [req]
                   (server/as-channel
                    req
                    {:on-open (fn [ch]
                                (future
                                  (server/send! ch {:status  200
                                                    :headers {"Content-Type" "application/json"}
                                                    :body    "{"}
                                                false)
                                  (Thread/sleep 3000)
                                  (try (server/send! ch "}" true) (catch Exception _ nil))))})))
        c (oauth/client {:client-id       fake-google/client-id
                         :client-secret   (oauth/secret secret-val)
                         :origin          fake-google/origin
                         :request-timeout (Duration/ofMillis 200)
                         :endpoints       (:endpoints stalled)})]
    (try
      (testing "token exchange aborts stalled response body"
        (let [t0 (System/nanoTime)
              res (oauth/exchange c {:code code-val :verifier "v" :nonce "n" :now (Instant/now)})]
          (is (= {:outcome "exchange_failed"} res))
          (is (< (elapsed-ms t0) 1000))))

      (testing "refresh aborts stalled response body"
        (let [t0 (System/nanoTime)
              res (oauth/refresh c (oauth/secret refresh-val) (Instant/now))]
          (is (= {:outcome "unavailable"} res))
          (is (< (elapsed-ms t0) 1000))))

      (testing "revoke aborts stalled response body"
        (let [t0 (System/nanoTime)
              res (oauth/revoke c (oauth/secret refresh-val))]
          (is (= "transient" res))
          (is (< (elapsed-ms t0) 1000))))
      (finally
        ((:stop! stalled)))))

  (testing "cert fetch aborts stalled response body during exchange"
    (let [fg (fake-google/start!)
          stalled-certs (start-server
                         (fn [req]
                           (server/as-channel
                            req
                            {:on-open (fn [ch]
                                        (future
                                          (server/send! ch {:status  200
                                                            :headers {"Content-Type" "application/json"}
                                                            :body    "{\"fake-kid-1\":\""}
                                                        false)
                                          (Thread/sleep 3000)
                                          (try (server/send! ch "\"}" true) (catch Exception _ nil))))})))
          c (oauth/client {:client-id       fake-google/client-id
                           :client-secret   (oauth/secret fake-google/client-secret)
                           :origin          fake-google/origin
                           :request-timeout (Duration/ofMillis 200)
                           :endpoints       (assoc (:endpoints fg) :certs (:certs (:endpoints stalled-certs)))})
          verifier (oauth/random-token)
          nonce (oauth/random-token)
          auth-url (oauth/authorization-url c {:intent "add" :state (oauth/random-token)
                                               :nonce nonce :verifier verifier})
          cb (fake-google/consent! fg auth-url "sub-slow-certs")
          t0 (System/nanoTime)
          res (oauth/exchange c {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})]
      (try
        (is (= {:outcome "identity_invalid"} res))
        (is (< (elapsed-ms t0) 1000))
        (finally
          ((:stop! stalled-certs))
          (fake-google/stop! fg))))))

(deftest oversized-response-body-fails-closed
  (let [oversized-json (str "{\"pad\":\"" (apply str (repeat 70000 "a")) "\"}")
        oversized-certs (str "{\"k\":\"" (apply str (repeat 270000 "b")) "\"}")
        srv (start-server
             (fn [{:keys [uri]}]
               {:status  200
                :headers {"Content-Type" "application/json"}
                :body    (if (= "/certs" uri) oversized-certs oversized-json)}))
        fg (fake-google/start!)
        c (oauth/client {:client-id       fake-google/client-id
                         :client-secret   (oauth/secret fake-google/client-secret)
                         :origin          fake-google/origin
                         :request-timeout (Duration/ofSeconds 2)
                         :endpoints       (:endpoints srv)})
        c-certs (oauth/client {:client-id       fake-google/client-id
                               :client-secret   (oauth/secret fake-google/client-secret)
                               :origin          fake-google/origin
                               :request-timeout (Duration/ofSeconds 2)
                               :endpoints       (assoc (:endpoints fg) :certs (:certs (:endpoints srv)))})
        verifier (oauth/random-token)
        nonce (oauth/random-token)
        auth-url (oauth/authorization-url c-certs {:intent "add" :state (oauth/random-token)
                                                   :nonce nonce :verifier verifier})
        cb (fake-google/consent! fg auth-url "sub-big-certs")]
    (try
      (is (= {:outcome "exchange_failed"}
             (oauth/exchange c {:code "c" :verifier "v" :nonce "n" :now (Instant/now)})))
      (is (= {:outcome "unavailable"}
             (oauth/refresh c (oauth/secret "r") (Instant/now))))
      (is (= "transient"
             (oauth/revoke c (oauth/secret "r"))))
      (is (= {:outcome "identity_invalid"}
             (oauth/exchange c-certs {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})))
      (finally
        ((:stop! srv))
        (fake-google/stop! fg)))))

(deftest invalid-request-timeout-is-refused
  (doseq [bad [Duration/ZERO (Duration/ofMillis -1) 1000 nil]]
    (let [ex (try
               (oauth/client {:client-id       fake-google/client-id
                              :client-secret   (oauth/secret fake-google/client-secret)
                              :origin          fake-google/origin
                              :request-timeout bad})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
      (is (= :ts-broker.oauth/client (:type (ex-data ex))) (pr-str bad)))))

(deftest fast-response-with-cache-control-verifies-id-token
  (let [fg (fake-google/start!)
        c (oauth/client {:client-id       fake-google/client-id
                         :client-secret   (oauth/secret fake-google/client-secret)
                         :origin          fake-google/origin
                         :request-timeout (Duration/ofSeconds 2)
                         :endpoints       (:endpoints fg)})
        verifier (oauth/random-token)
        nonce (oauth/random-token)
        auth-url (oauth/authorization-url c {:intent "add" :state (oauth/random-token)
                                             :nonce nonce :verifier verifier})
        cb (fake-google/consent! fg auth-url "sub-ok")
        res (oauth/exchange c {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})]
    (try
      (is (= "exchanged" (:outcome res)))
      (is (= "sub-ok" (:subject res)))
      (is (oauth/secret? (:refresh-token res)))
      (is (not (str/includes? (json/generate-string (update res :refresh-token str))
                              (oauth/reveal (:refresh-token res)))))
      (finally
        (fake-google/stop! fg)))))

(ns ts-broker.connector-test
  (:require
   [babashka.fs :as fs]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.connections :as connections]
   [ts-broker.connector :as connector]
   [ts-broker.contract-world :as world]
   [ts-broker.store :as store])
  (:import
   [java.io BufferedReader InputStreamReader StringWriter]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ServerSocketChannel SocketChannel]
   [java.time Duration]
   [java.util.concurrent CountDownLatch]))

(def ^:dynamic *dir* nil)
(def ^:dynamic *store* nil)
(def ^:dynamic *log* nil)

(def definitions
  (set (map (juxt :id :name :member) (:definitions world/world))))

(defn- with-world [f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-connector"})
        db (str (fs/path dir "broker.db"))
        st (store/start! db {:audit-out (fn [_])})
        log (StringWriter.)
        err *err*]
    (world/seed! db world/world)
    (alter-var-root #'*err* (constantly log))
    (try
      (binding [*dir* dir *store* st *log* log]
        (f))
      (finally
        (alter-var-root #'*err* (constantly err))
        (store/stop! st)
        (fs/delete-tree dir)))))

(use-fixtures :each with-world)

(def ^:private me (System/getProperty "user.name"))

(defn- start!
  "Starts a connector server at `name` in the test directory. It serves
  the user that runs the tests unless `:peer-user` names another."
  ([name] (start! name {}))
  ([name opts]
   (connector/start! *store* (str (fs/path *dir* name))
                     (merge {:peer-user me :definitions definitions :configured? true} opts))))

(defn- connect ^SocketChannel [server]
  (doto (SocketChannel/open StandardProtocolFamily/UNIX)
    (.connect (UnixDomainSocketAddress/of (str (:path server))))))

(defn- send! [^SocketChannel ch ^String s]
  (.write ch (ByteBuffer/wrap (.getBytes s "UTF-8"))))

(defn- reader ^BufferedReader [^SocketChannel ch]
  (BufferedReader. (InputStreamReader. (Channels/newInputStream ch) "UTF-8")))

(defn- next-answer [^BufferedReader in]
  (some-> (.readLine in) (json/parse-string true)))

(defn- closed-within? [^SocketChannel ch ms]
  (let [read (future (.read ch (ByteBuffer/allocate 1)))]
    (= -1 (deref read ms ::open))))

(def status-line
  (json/generate-string {:v 1 :op "status" :member "casey"
                         :definition (select-keys (first (:definitions world/world)) [:id :name])}))

(defn- exchange
  "Sends `line` on a new connection and returns `{:response r :close c}`:
  the first answer, and whether the server closed the connection after
  it. A second request tells an open connection from a closed one. A
  server that closes with unread bytes resets the connection."
  [server line]
  (with-open [ch (connect server)]
    (let [in (reader ch)
          send-quietly! #(try (send! ch (str % "\n")) (catch java.io.IOException _ nil))]
      (send-quietly! line)
      (let [response (next-answer in)]
        (send-quietly! status-line)
        {:response response
         :close    (try (nil? (.readLine in)) (catch java.net.SocketException _ true))}))))

(def ^:private secrets
  "Stored values that no answer or log line may hold: refresh tokens,
  Google subjects and Google calendar IDs of the seeded world."
  (concat (map :credentialHandle (vals (:connections world/world)))
          (map name (keys (:connections world/world)))
          (for [{:keys [selections]} (vals (:links world/world))
                {:keys [calendarId]} selections]
            (str "google-" calendarId))))

(deftest frozen-cases-answer-over-the-socket
  (let [served (start! "served.sock")
        foreign (start! "foreign.sock" {:peer-user "household-swamp"})]
    (try
      (doseq [{:keys [case input expect]} (world/fixture "socket")
              :let [server (if (= (:swampUser world/world) (:peer input)) served foreign)
                    line (or (:raw input) (json/generate-string (:request input)))
                    got (exchange server line)]]
        (testing case
          (is (= expect got))
          (is (not-any? #(str/includes? (json/generate-string got) %) secrets))))
      (finally
        (connector/stop! served)
        (connector/stop! foreign)))))

(deftest the-peer-check-reads-the-real-peer-user
  (let [server (start! "connector.sock" {:peer-user "household-swamp"})]
    (try
      (with-open [ch (connect server)]
        (let [in (reader ch)]
          (is (= {:v 1 :ok false :error "peer"} (next-answer in))
              "a foreign peer is refused before it sends a line")
          (is (nil? (.readLine in)))))
      (finally
        (connector/stop! server)))))

(deftest a-long-or-unterminated-line-is-malformed-and-closes
  (let [server (start! "connector.sock")
        long-line (str "{\"v\":1,\"op\":\"status\",\"pad\":\"" (apply str (repeat 16384 "x")) "\"}")]
    (try
      (is (= {:response {:v 1 :ok false :error "malformed"} :close true}
             (exchange server long-line)))
      (with-open [ch (connect server)]
        (let [in (reader ch)]
          (send! ch status-line)
          (.shutdownOutput ch)
          (is (= [{:v 1 :ok false :error "malformed"} nil] [(next-answer in) (.readLine in)]))))
      (finally
        (connector/stop! server)))))

(deftest a-request-must-be-one-strict-object
  (let [server (start! "connector.sock")
        malformed {:response {:v 1 :ok false :error "malformed"} :close false}]
    (try
      (doseq [line [""
                    "[]"
                    "\"status\""
                    (str/replace status-line "\"member\":\"casey\"" "\"member\":\"casey\",\"member\":\"viki\"")
                    (str/replace status-line "\"member\":\"casey\"" "\"member\":\"Casey\"")
                    (str/replace status-line "\"member\":\"casey\"" "\"member\":7")]]
        (is (= malformed (exchange server line)) line))
      (is (= {:response {:v 1 :ok false :error "version"} :close false}
             (exchange server (str/replace status-line "\"v\":1" "\"v\":1.0")))
          "the version is the integer 1")
      (is (= {:response {:v 1 :ok false :error "malformed"} :close false}
             (exchange server (json/generate-string {:v 1 :op "calendars" :member "casey" :accountId 7
                                                     :definition (select-keys (first (:definitions world/world)) [:id :name])}))))
      (finally
        (connector/stop! server)))))

(deftest a-calendar-without-a-stored-name-is-shown-unnamed
  (let [account "acct_caseypersonalaaaaaaaaaaaaa"
        calendar "cal_birthdaysaaaaaaaaaaaaaaaaa"
        db (sq/open (:path *store*))
        _ (sq/execute! db ["update google_selection set name = null where calendar_id = ?" calendar])
        _ (sq/close! db)
        server (start! "connector.sock")]
    (try
      (let [got (exchange server (json/generate-string {:v 1 :op "calendars" :member "casey" :accountId account
                                                        :definition (select-keys (first (:definitions world/world)) [:id :name])}))]
        (is (= {:response {:v 1 :ok true :accountId account
                           :calendars [{:calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa" :name "Family" :access "edit"}
                                       {:calendarId calendar :name "Unnamed calendar" :access "read"}]}
                :close false}
               got))
        (is (not-any? #(str/includes? (json/generate-string got) %) secrets)))
      (is (nil? (:name (second (:calendars (store/read *store* #(connections/calendars % "casey" account))))))
          "the store keeps no name")
      (finally
        (connector/stop! server)))))

(deftest a-connection-answers-requests-in-sequence
  (let [server (start! "connector.sock")]
    (try
      (with-open [ch (connect server)]
        (let [in (reader ch)]
          (send! ch (str status-line "\nnot json\n" status-line "\n"))
          (is (= [true false true] (map :ok (repeatedly 3 #(next-answer in)))))))
      (finally
        (connector/stop! server)))))

(deftest status-reports-an-absent-oauth-client
  (let [server (start! "connector.sock" {:configured? false})]
    (try
      (is (= {:v 1 :ok true :configured false :accounts {:connected 3 :reconnect_required 0 :disabled 0}}
             (:response (exchange server status-line))))
      (finally
        (connector/stop! server)))))

(deftest an-idle-connection-closes
  (let [server (start! "connector.sock" {:read-timeout-ms 200})]
    (try
      (with-open [ch (connect server)]
        (send! ch "{\"v\":")
        (is (closed-within? ch 2000)))
      (finally
        (connector/stop! server)))))

(deftest at-most-eight-connections-are-open
  (let [server (start! "connector.sock")
        open (vec (repeatedly 8 #(connect server)))]
    (try
      (with-open [extra (connect server)]
        (is (closed-within? extra 2000) "the ninth connection is refused"))
      (is (not (closed-within? (first open) 200)))
      (run! #(.close ^SocketChannel %) open)
      (Thread/sleep 100)
      (is (true? (:ok (:response (exchange server status-line)))) "closed connections free their slots")
      (finally
        (run! #(.close ^SocketChannel %) open)
        (connector/stop! server)))))

(deftest a-busy-store-answers-unavailable
  (let [server (start! "connector.sock" {:read-wait (Duration/ofMillis 100)})
        release (CountDownLatch. 1)
        held (CountDownLatch. (:readers *store*))
        holders (doall (repeatedly (:readers *store*)
                                   #(future (store/read *store* (fn [_] (.countDown held) (.await release))))))]
    (try
      (.await held)
      (is (= {:response {:v 1 :ok false :error "unavailable"} :close false}
             (exchange server status-line)))
      (.countDown release)
      (run! deref holders)
      (is (true? (:ok (:response (exchange server status-line)))))
      (finally
        (.countDown release)
        (connector/stop! server)))))

(deftest stop-removes-the-socket-and-a-restart-serves-again
  (let [path (fs/path *dir* "connector.sock")
        server (start! "connector.sock")
        ch (connect server)]
    (try
      (is (= "rw-rw----" (fs/posix->str (fs/posix-file-permissions path))))
      (send! ch (str status-line "\n"))
      (is (true? (:ok (next-answer (reader ch)))) "the connection is accepted before stop")
      (connector/stop! server)
      (is (not (fs/exists? path)))
      (is (closed-within? ch 2000) "stop closes an open connection")
      (finally
        (.close ch)))
    (with-open [_stale (doto (ServerSocketChannel/open StandardProtocolFamily/UNIX)
                         (.bind (UnixDomainSocketAddress/of path)))])
    (let [restarted (start! "connector.sock")]
      (try
        (is (true? (:ok (:response (exchange restarted status-line)))) "a restart replaces a stale socket")
        (finally
          (connector/stop! restarted))))))

(deftest logs-name-no-request-content
  (let [served (start! "served.sock")
        foreign (start! "foreign.sock" {:peer-user "household-swamp"})]
    (try
      (doseq [{:keys [input]} (world/fixture "socket")
              :let [server (if (= (:swampUser world/world) (:peer input)) served foreign)]]
        (exchange server (or (:raw input) (json/generate-string (:request input)))))
      (exchange served (str "{\"v\":1,\"op\":\"status\",\"pad\":\"" (apply str (repeat 16384 "x")) "\"}"))
      (finally
        (connector/stop! served)
        (connector/stop! foreign)))
    (let [log (str *log*)]
      (is (str/includes? log "refused peer") "the scan reads the server's log")
      (doseq [s (concat secrets ["acct_" "cal_" "1111" "6666" "google-calendar" "Family" "status casey" "xxxx"])]
        (is (not (str/includes? log s)) s)))))

(ns nixcfg.tower.service-test
  (:require
   [babashka.fs :as fs]
   [babashka.http-client :as client]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.service :as service]
   [org.httpkit.server :as http])
  (:import
   [java.io ByteArrayInputStream]
   [java.time Instant]))

(def ^:private calm (fixtures/snapshot "calm"))

(def ^:private now (Instant/parse (:at calm)))

(deftest a-second-tick-of-the-same-reads-adds-no-event
  (let [{w1 :world a1 :added} (service/step {:rev 0 :events []} calm now 30 {} #{})
        {w2 :world a2 :added} (service/step w1 calm now 30 {} #{})]
    (is (= [1 2 true [] (:state w1)]
           [(:rev w1) (:rev w2) (pos? (count a1)) a2 (:state w2)]))))

(defn- scenario [name] (str (io/file (io/resource (str "scenarios/" name ".edn")))))

(defn- run-ticks [read-raw n]
  (reduce (fn [w _] (:world (service/step w (read-raw (:raw w) now) now 0 {} #{})))
          {:rev 0 :raw {} :events []} (range n)))

(deftest a-fake-serve-that-stops-answering-goes-stale
  (let [w (run-ticks (service/fake-reader (scenario "fake-down-serve")) 5)]
    (is (= [false "fake: connection refused" true ["tower/serve-down"]]
           [(get-in w [:state :sources :serve :ok?])
            (get-in w [:state :sources :serve :error])
            (some? (get-in w [:state :sources :serve :read-at]))
            (mapv #(subs (:id %) 0 16) (filter #(= "diff" (:from %)) (:events w)))]))))

(deftest the-needs-you-scenario-ends-with-a-frozen-queue-and-a-held-machine
  (let [w (run-ticks (service/fake-reader (scenario "needs-you")) 3)]
    (is (= ["queue-casey" "held"] (mapv :rule (get-in w [:state :needs-you]))))))

(deftest a-failed-read-keeps-needs-you-and-marks-it-stale
  (let [held   (update calm :deploys conj {:model "deploy-addams" :spec "hold" :version 9
                                           :attributes {:hold {:reason "unknown" :run "r" :since (:at calm)}}})
        failed (-> held
                   (assoc-in [:sources :deploys] {:ok? false :error "HTTP 503"})
                   (assoc :deploys (:deploys calm)))
        worlds (rest (reductions #(:world (service/step %1 %2 now 0 {} #{})) {:rev 0 :events []}
                                 [held failed held]))]
    (is (= [[["held/addams/r"] true] [["held/addams/r"] false] [["held/addams/r"] true]]
           (mapv (juxt #(mapv :id (get-in % [:state :needs-you]))
                       #(get-in % [:state :sources :needs-you :ok?]))
                 worlds)))))

(defn- post
  ([svc uri body] (post svc uri body {}))
  ([svc uri body headers]
   ((service/handler svc) {:request-method :post :uri uri
                           :headers (merge {"content-type" "application/json" "host" "127.0.0.1:9092"} headers)
                           :body (ByteArrayInputStream. (.getBytes (json/generate-string body)))})))

(defn- service [state]
  {:world (atom {:rev 1 :state state :events []}) :marks (atom {:looked {} :dismissed {}})
   :clients (atom #{}) :state-dir (str (fs/create-temp-dir))})

(defn- read-frame! [reader]
  (let [pending (future
                  (when-let [line (.readLine reader)]
                    (let [data (.readLine reader)]
                      (.readLine reader)
                      [(subs line 7) (json/parse-string (subs data 6) true)])))]
    (deref pending 1000 :timeout)))

(deftest stream-publishes-content-changes-without-queuing-calm-ticks
  (fs/with-temp-dir [dir {}]
    (let [reads (atom (assoc calm :sweeps []))
          read-raw (fn [_ at]
                     (-> @reads
                         (assoc :at (str at))
                         (assoc-in [:sources :serve :read-at] (str at))))
          svc (assoc (service nil) :state-dir (str dir) :opts {} :read-raw read-raw)
          server (http/run-server (service/handler svc) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
          url (str "http://127.0.0.1:" (http/server-port server))]
      (try
        (service/tick! svc)
        (with-open [r (io/reader (:body (client/get (str url "/stream") {:as :stream :timeout 1000})))]
          (let [[kind snap] (read-frame! r)
                _ (do (service/tick! svc)
                      (service/tick! svc)
                      (swap! reads assoc :sweeps [{:runId "s1" :status "succeeded" :startedAt (str now)}])
                      (service/tick! svc))
                [state-kind state] (read-frame! r)]
            (is (= ["snapshot" "state" (+ 3 (:rev snap))] [kind state-kind (:rev state)]))
            (when (= "state" state-kind)
              (let [[events-kind events] (read-frame! r)]
                (is (= ["events" ["sweep/s1"]] [events-kind (mapv :id (:events events))]))))))
        (finally @(http/server-stop! server))))))

(deftest a-tick-during-connect-comes-after-the-snapshot
  (fs/with-temp-dir [dir {}]
    (let [entered (promise)
          release (promise)
          derefs  (atom 0)
          marks   (reify clojure.lang.IDeref
                    (deref [_]
                      (when (= 1 (swap! derefs inc))
                        (deliver entered true)
                        @release)
                      {:looked {} :dismissed {}}))
          svc     (assoc (service nil) :marks marks :state-dir (str dir) :opts {}
                         :read-raw (fn [_ at] (assoc calm :at (str at))))
          server  (http/run-server (service/handler svc) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
          url     (str "http://127.0.0.1:" (http/server-port server))]
      (try
        (let [body (future (:body (client/get (str url "/stream") {:as :stream :timeout 3000})))]
          (deref entered 2000 nil)
          (let [tick (future (service/tick! svc))]
            (Thread/sleep 200)
            (deliver release true)
            @tick
            (with-open [r (io/reader (deref body 3000 nil))]
              (let [[kind snap] (read-frame! r)
                    [next-kind next] (read-frame! r)]
                (is (= ["snapshot" 1 "state" 2] [kind (:rev snap) next-kind (:rev next)]))))))
        (finally @(http/server-stop! server))))))

(deftest heartbeat-continues-without-pretending-a-blocked-poll-is-current
  (fs/with-temp-dir [dir {}]
    (let [blocked (promise)
          svc (service/start! {:port 0 :state-dir (str dir) :poll-seconds 3600 :heartbeat-ms 50
                               :read-raw (fn [_ _] @blocked)})
          url (str "http://127.0.0.1:" (http/server-port (:server svc)))
          body (:body (client/get (str url "/stream") {:as :stream :timeout 1000}))]
      (try
        (let [r (io/reader body)
              [kind _] (read-frame! r)
              [ping-kind ping] (read-frame! r)]
          (is (= ["snapshot" "ping" true nil {}]
                 [kind ping-kind (string? (:at ping)) (:as-of ping) (:source-age-s ping)])))
        (finally
          (service/stop! svc)
          (.close body)
          (deliver blocked calm))))))

(deftest writes-reject-cross-origin-simple-and-rebound-requests
  (let [svc (service nil)
        mark {:client "tui" :at "2026-12-03T17:00:00Z"}]
    (is (= [[403 415 403 204] {"tui" "2026-12-03T17:00:00Z"}]
           [(mapv #(:status (post svc "/looked" mark %))
                  [{"origin" "https://unrelated.example"}
                   {"content-type" "text/plain"}
                   {"host" "unrelated.example:9092" "origin" "http://unrelated.example:9092"}
                   {"origin" "http://127.0.0.1:9092"}])
            (:looked (service/load-marks (:state-dir svc)))]))))

(deftest dismiss-takes-only-a-dismissable-item
  (let [svc (service {:needs-you [{:id "rejected/r1" :rule "rejected-mine" :dismissable? true}
                                  {:id "held/addams/r" :rule "held" :dismissable? false}]})]
    (is (= [404 409 202 ["rejected/r1"]]
           [(:status (post svc "/dismiss" {:id "nope"}))
            (:status (post svc "/dismiss" {:id "held/addams/r"}))
            (:status (post svc "/dismiss" {:id "rejected/r1"}))
            (keys (:dismissed (service/load-marks (:state-dir svc))))]))))

(deftest looked-keeps-each-clients-mark
  (let [svc (service nil)]
    (is (= [204 400 {"tui" "2026-12-03T17:00:00Z"}]
           [(:status (post svc "/looked" {:client "tui" :at "2026-12-03T17:00:00Z"}))
            (:status (post svc "/looked" {:client "tui" :at "yesterday"}))
            (:looked (service/load-marks (:state-dir svc)))]))))

(deftest a-failed-event-save-does-not-lose-the-tick-or-its-events
  (fs/with-temp-dir [dir {}]
    (let [blocked (fs/path dir "blocked")
          svc (assoc (service nil) :state-dir (str (fs/path blocked "state"))
                     :opts {} :read-raw (fn [_ _] calm))]
      (spit (str blocked) "not a directory")
      (let [first-tick (try (service/tick! svc) (catch Exception _ nil))]
        (fs/delete blocked)
        (service/tick! svc)
        (is (= [true (count (:events @(:world svc)))]
               [(pos? (count (:events first-tick))) (count (service/load-events (:state-dir svc)))]))))))

(deftest concurrent-successful-marks-survive-restart
  (let [svc (service nil)
        at "2026-12-03T17:00:00Z"
        clients (mapv #(str "tui" %) (range 16))
        ready (promise)
        writes (mapv (fn [client] (future @ready (:status (post svc "/looked" {:client client :at at})))) clients)]
    (deliver ready true)
    (is (= [(repeat 16 204) (zipmap clients (repeat at))]
           [(mapv #(deref % 3000 :timeout) writes) (:looked (service/load-marks (:state-dir svc)))]))))

(deftest a-damaged-marks-file-does-not-prevent-startup
  (fs/with-temp-dir [dir {}]
    (spit (str (fs/path dir "marks.edn")) "{:looked")
    (is (= {:looked {} :dismissed {}}
           (try (service/load-marks dir) (catch Exception _ :failed))))))

(deftest a-failed-mark-write-does-not-commit-in-memory
  (fs/with-temp-dir [dir {}]
    (let [blocked (fs/path dir "blocked")
          svc (assoc (service nil) :state-dir (str (fs/path blocked "state")))]
      (spit (str blocked) "not a directory")
      (is (= [503 {}]
             [(try (:status (post svc "/looked" {:client "tui" :at "2026-12-03T17:00:00Z"}))
                   (catch Exception _ :failed))
              (:looked @(:marks svc))])))))

(deftest a-restart-keeps-the-events-without-repeats
  (let [dir (str (fs/create-temp-dir))
        svc {:world (atom {:rev 0 :raw {} :events (service/load-events dir)}) :marks (atom {:looked {} :dismissed {}})
             :clients (atom #{}) :state-dir dir :opts {} :read-raw (fn [_ _] calm)}
        n   (count (:events (service/tick! svc)))
        svc (assoc svc :world (atom {:rev 0 :raw {} :events (service/load-events dir)}))]
    (testing "the first tick after the restart finds every record event already kept"
      (is (= [n n n] [(count (:events @(:world svc)))
                      (count (:events (service/tick! svc)))
                      (count (fs/read-all-lines (fs/path dir "events.jsonl")))])))))

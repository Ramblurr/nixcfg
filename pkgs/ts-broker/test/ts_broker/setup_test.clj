(ns ts-broker.setup-test
  (:require
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [clojure.walk :as walk]
   [ts-broker.contract-world :as world]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream StringWriter]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels SocketChannel]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch]))

(def overlay (world/fixture "transport-world"))

(def transport-world (assoc world/world :calendars (:calendars overlay)))

(def definitions
  (set (map (juxt :id :name :member) (:definitions world/world))))

(def ^:private me (System/getProperty "user.name"))

(def ^:dynamic *dir* nil)
(def ^:dynamic *store* nil)
(def ^:dynamic *log* nil)

(defn- with-world [f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-setup"})
        db (str (fs/path dir "broker.db"))
        st (store/start! db {:audit-out (fn [_])})
        log (StringWriter.)
        err *err*]
    (world/seed! db transport-world)
    (alter-var-root #'*err* (constantly log))
    (try
      (binding [*dir* dir *store* st *log* log]
        (f))
      (finally
        (alter-var-root #'*err* (constantly err))
        (store/stop! st)
        (fs/delete-tree dir)))))

(use-fixtures :each with-world)

(defn- registry
  ([] (registry {}))
  ([opts] (setup/registry *store* definitions opts)))

(defn- start!
  "Starts a setup server at `name` in the test directory. It serves the
  user that runs the tests unless `:peer-user` names another."
  [reg name opts]
  (setup/start! reg (str (fs/path *dir* name)) (merge {:peer-user me} opts)))

(defn- connect ^SocketChannel [server]
  (doto (SocketChannel/open StandardProtocolFamily/UNIX)
    (.connect (UnixDomainSocketAddress/of (str (:path server))))))

(defn- read-all
  "Returns everything `ch` sends until it closes, as a string."
  [^SocketChannel ch]
  (let [in (Channels/newInputStream ch)
        out (ByteArrayOutputStream.)]
    (try
      (.transferTo in out)
      (catch java.io.IOException _ nil))
    (.toString out "UTF-8")))

(defn- exchange
  "Sends `bytes` on a new connection, ends the stream when `end?`, and
  returns the answer lines until the server closes the connection."
  [server ^bytes bytes end?]
  (with-open [ch (connect server)]
    (let [sent (future (try
                         (.write ch (ByteBuffer/wrap bytes))
                         (when end? (.shutdownOutput ch))
                         (catch java.io.IOException _ nil)))
          lines (str/split-lines (read-all ch))]
      (deref sent 5000 nil)
      (mapv #(json/parse-string % true) lines))))

(defn- frame-bytes
  "Returns the bytes of a fixture frame step: its `frame` as one JSON line,
  or its `raw` parts joined, and whether the stream ends after them."
  [{:keys [frame raw]}]
  (if frame
    [(.getBytes (str (json/generate-string frame) "\n") "UTF-8") false]
    (let [out (ByteArrayOutputStream.)]
      (doseq [part (if (string? raw) [raw] raw)]
        (.writeBytes out (cond
                           (string? part) (.getBytes ^String part "UTF-8")
                           (:repeat part) (.getBytes ^String (apply str (repeat (:count part) (:repeat part))) "UTF-8")
                           (:hex part) (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16))
                                                        (partition 2 (:hex part)))))))
      [(.toByteArray out) true])))

;; Minted IDs in expectations

(def ^:private world-ids
  (set (re-seq #"(?:acct|cal|stp|rvk)_[a-z2-7]+"
               (str (json/generate-string world/world) (json/generate-string overlay)))))

(defn- placeholder [x]
  (when (string? x)
    (when-let [[_ kind] (re-matches #"\$(cal|stp):.+" x)]
      kind)))

(defn- match
  "Returns `bound`, with new placeholders of `expected` bound to the IDs
  of `actual`, or nil when `actual` does not match. A placeholder binds
  only an ID of its kind that the world and other placeholders lack."
  [bound expected actual]
  (let [kind (placeholder expected)]
    (cond
      (and kind (contains? bound expected)) (when (= (bound expected) actual) bound)
      kind (when (and (string? actual)
                      (re-matches (re-pattern (str kind "_[a-z2-7]{26}")) actual)
                      (not (world-ids actual))
                      (not (some #{actual} (vals bound))))
             (assoc bound expected actual))
      (map? expected) (when (and (map? actual) (= (set (keys expected)) (set (keys actual))))
                        (reduce (fn [b k] (or (match b (expected k) (actual k)) (reduced nil))) bound (keys expected)))
      (sequential? expected) (when (and (sequential? actual) (= (count expected) (count actual)))
                               (reduce (fn [b [e a]] (or (match b e a) (reduced nil))) bound (map vector expected actual)))
      :else (when (= expected actual) bound))))

(defn- substitute [bound x]
  (walk/postwalk #(if (contains? bound %) (bound %) %) x))

;; Steps

(defn- fixture-session [{:keys [state candidates failure]}]
  (cond-> {:state state}
    candidates (assoc :candidates (mapv (fn [{:keys [calendar-id name access-role]}]
                                          {:calendarId calendar-id :name name :accessRole access-role})
                                        candidates))
    failure (assoc :failure failure)))

(defn- await-slots
  "Waits until `server` serves `n` connections."
  [server n]
  (loop [tries 200]
    (when (and (< (count @(:open server)) n) (pos? tries))
      (Thread/sleep 10)
      (recur (dec tries)))))

(defn- frame-step [{:keys [served foreign slow]} {:keys [peer arrivalMs activeConnections] :as step}]
  (let [server (cond
                 (not= "household-swamp" peer) foreign
                 (and arrivalMs (< 10000 arrivalMs)) slow
                 :else served)
        held (doall (repeatedly (or activeConnections 0) #(connect server)))]
    (try
      (await-slots server (count held))
      (let [[bytes end?] (frame-bytes step)
            answers (if (= server slow)
                      (with-open [ch (connect server)] (mapv #(json/parse-string % true) (str/split-lines (read-all ch))))
                      (exchange server bytes end?))]
        (is (= 1 (count answers)) "one answer line, then the server closes")
        (first answers))
      (finally
        (run! #(.close ^SocketChannel %) held)))))

(defn- run-step
  "Runs fixture `step` against the registry and servers in `env`, and
  returns its result in the fixture's shape, or `::skipped`."
  [{:keys [reg now] :as env} {:keys [step login setup accountId line] :as s}]
  (case step
    "frame" (frame-step env s)
    "session" (let [member (get-in @(:sessions reg) [setup :member])]
                (fixture-session (setup/session reg member setup)))
    "stream" (let [member (world/member-of login)
                   view (when member (setup/session reg member setup))]
               (cond
                 (nil? member) {:status 403 :error "not_member"}
                 (nil? view) {:status 404}
                 :else (merge {:status 200} (walk/keywordize-keys (setup/picker-state view)))))
    "open" (let [{:keys [error] opened :setup} (setup/open! reg (world/member-of login) accountId)]
             (if error {:status 404} {:status 200 :setup opened}))
    "change" (do (assert (= "clock" (:op s)))
                 (reset! now (Instant/parse (:now s)))
                 {:changed "clock"})
    "authorize" (if (= "calendar.calendarList.list" (:operation line))
                  {:answer (if-let [reason (setup/authorize-setup reg {:member        (:member line)
                                                                       :account-id    (:accountId line)
                                                                       :definition-id (get-in line [:definition :id])
                                                                       :setup         (:setup line)})]
                             {:decision "deny" :reason reason}
                             {:decision "allow"})}
                  ::skipped)))

(defn- expectation
  "Returns the part of `expected` this port checks for `step`: only the
  answer of a setup authorization, since the authorization socket is not
  served here."
  [step expected]
  (if (= "authorize" (:step step)) (select-keys expected [:answer]) expected))

(defn- sentinels
  "Returns every Google calendar ID and bearer of the world, and every
  `providerId` the case sends, in lower case."
  [steps]
  (map str/lower-case
       (concat (vals (:calendars overlay))
               (:foreignCalendars overlay)
               (map :bearer (vals (:tokens overlay)))
               (for [{:keys [frame]} steps
                     {:keys [providerId]} (:calendars frame)]
                 providerId)
               (for [{:keys [raw]} steps
                     :when (sequential? raw)
                     :let [[s] (filter string? raw)]
                     :when (and s (str/includes? s "c_bulk-000"))]
                 "c_bulk-000"))))

(defn- seed-sessions! [reg]
  (reset! (:sessions reg)
          (update-vals (update-keys (:setupSessions overlay) name)
                       (fn [{:keys [member accountId definition state expiresAt]}]
                         {:member     member
                          :account-id accountId
                          :definition definition
                          :state      state
                          :expires-at (Instant/parse expiresAt)
                          :candidates []}))))

(deftest frozen-setup-report-cases
  (doseq [{:keys [case input expect]} (world/fixture "setup-report")]
    (testing case
      (with-world
        (fn []
          (let [now (atom (Instant/parse (:now overlay)))
                reg (registry {:clock #(deref now)})
                env {:reg     reg
                     :now     now
                     :served  (start! reg "served.sock" {})
                     :foreign (start! reg "foreign.sock" {:peer-user "household-swamp"})
                     :slow    (start! reg "slow.sock" {:read-timeout-ms 200})}
                steps (:steps input)]
            (seed-sessions! reg)
            (try
              (loop [bound {} [[step expected] & more] (map vector steps expect)]
                (when step
                  (let [got (run-step env (substitute bound step))]
                    (if (= ::skipped got)
                      (recur bound more)
                      (let [checked (expectation step expected)
                            next-bound (match bound checked got)]
                        (is (some? next-bound) (str (:step step) ": expected " (pr-str checked) " got " (pr-str got)))
                        (let [text (str/lower-case (json/generate-string got))]
                          (doseq [s (sentinels steps)]
                            (is (not (str/includes? text s)) (str "leak in " (:step step)))))
                        (recur (or next-bound bound) more))))))
              (finally
                (run! setup/stop-server! (vals (select-keys env [:served :foreign :slow])))
                (setup/stop! reg)))))))))

(def ^:private casey-definition {"id" "11111111-2222-4333-8444-555555555555" "name" "google-calendar-casey"})

(defn- report-line
  "Returns a complete report from Casey's definition for `account-id` and
  session `setup` with `calendars`, as one JSON line."
  [account-id setup calendars]
  (json/generate-string {"v" 1 "op" "report" "definition" casey-definition "member" "casey"
                         "accountId" account-id "setup" setup "complete" true "calendars" calendars}))

(def ^:private choir {"providerId" "c_choir@group.calendar.example.test" "summary" "Choir" "accessRole" "reader"})

(defn- subscription
  "Subscribes to `member`'s session `setup` and returns a promise of the
  view it ends with."
  [reg member setup]
  (let [p (promise)]
    (setup/subscribe! reg member setup #(deliver p %))
    p))

(deftest concurrent-reports-publish-once
  (let [reg (registry)
        server (start! reg "setup.sock" {})
        {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        ended (subscription reg "casey" stp)
        line (.getBytes (str (report-line "acct_caseypersonalaaaaaaaaaaaaa" stp [choir]) "\n") "UTF-8")
        go (CountDownLatch. 1)
        over-socket (doall (repeatedly 2 #(future (.await go) (first (exchange server line false)))))
        direct (doall (repeatedly 6 #(future (.await go) (json/parse-string (json/generate-string (setup/report! reg line)) true))))]
    (try
      (.countDown go)
      (is (= {{:v 1 :ok true :state "reported" :count 1} 1
              {:v 1 :ok false :error "setup"} 7}
             (frequencies (map deref (concat over-socket direct)))))
      (is (= "reported" (:state (deref ended 1000 nil))) "the subscriber hears the one publication")
      (finally
        (setup/stop-server! server)
        (setup/stop! reg)))))

(deftest an-open-session-expires-on-time-and-tells-its-subscriber
  (let [reg (registry {:ttl (Duration/ofSeconds 1)})
        {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        ended (subscription reg "casey" stp)]
    (try
      (is (= {:state "expired"} (deref ended 3000 ::waiting)))
      (is (= {"v" 1 "ok" false "error" "setup_expired"}
             (setup/report! reg (.getBytes (report-line "acct_caseypersonalaaaaaaaaaaaaa" stp [choir]) "UTF-8"))))
      (is (= {:state "expired"} (setup/session reg "casey" stp)) "a late report changes nothing")
      (finally
        (setup/stop! reg)))))

(deftest supersession-and-a-failed-start-end-sessions-for-their-subscribers
  (let [reg (registry)
        {first-stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        superseded (subscription reg "casey" first-stp)
        {second-stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        refused (subscription reg "casey" second-stp)]
    (try
      (is (= {:state "failed" :failure "superseded"} (deref superseded 1000 ::waiting)))
      (is (true? (setup/fail! reg second-stp "swamp_unavailable")))
      (is (= {:state "failed" :failure "swamp_unavailable"} (deref refused 1000 ::waiting)))
      (is (false? (setup/fail! reg second-stp "start_refused")) "an ended session stays as it ended")
      (is (= {:state "failed" :failure "swamp_unavailable"}
             (deref (subscription reg "casey" second-stp) 0 ::waiting))
          "a subscriber after the end hears the final state at once")
      (is (nil? (setup/subscribe! reg "viki" second-stp identity)) "another member cannot subscribe")
      (finally
        (setup/stop! reg)))))

(deftest a-link-disconnected-during-discovery-publishes-nothing
  (let [reg (registry)
        {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")]
    (try
      (is (= {:outcome "revoking"}
             (dissoc (store/write! *store* {:command :google/disconnect :actor "casey" :member "casey"
                                            :account-id "acct_caseypersonalaaaaaaaaaaaaa"
                                            :confirm "acct_caseypersonalaaaaaaaaaaaaa"})
                     :retry-ref))
          "the link is gone")
      (is (= {"v" 1 "ok" false "error" "setup"}
             (setup/report! reg (.getBytes (report-line "acct_caseypersonalaaaaaaaaaaaaa" stp [choir]) "UTF-8"))))
      (is (= {:state "failed" :failure "not_found"} (setup/session reg "casey" stp)))
      (is (= {:error "not_found"} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")))
      (finally
        (setup/stop! reg)))))

(deftest the-registry-holds-a-bounded-number-of-sessions
  (let [now (atom (Instant/parse "2026-12-22T10:00:00Z"))
        reg (registry {:clock #(deref now) :max-sessions 3})
        open! #(:setup (setup/open! reg (first %) (second %)))
        a (open! ["casey" "acct_caseypersonalaaaaaaaaaaaaa"])
        b (open! ["casey" "acct_caseysharedaaaaaaaaaaaaaaa"])
        c (open! ["viki" "acct_vikinewaaaaaaaaaaaaaaaaaaa"])]
    (try
      (is (every? some? [a b c]))
      (is (= {:error "busy"} (setup/open! reg "viki" "acct_vikiclubaaaaaaaaaaaaaaaaaa"))
          "open sessions are never dropped to make room")
      (setup/fail! reg a "start_refused")
      (is (some? (open! ["viki" "acct_vikiclubaaaaaaaaaaaaaaaaaa"])) "the oldest ended session makes room")
      (is (nil? (setup/session reg "casey" a)))
      (reset! now (Instant/parse "2026-12-22T10:13:00Z"))
      (is (some? (open! ["casey" "acct_caseyclubaaaaaaaaaaaaaaaaa"])) "sessions long past their expiry go")
      (is (= [nil nil] [(setup/session reg "casey" b) (setup/session reg "viki" c)]))
      (finally
        (setup/stop! reg)))))

(deftest logs-name-no-frame-content
  (let [reg (registry)
        served (start! reg "served.sock" {})
        foreign (start! reg "foreign.sock" {:peer-user "household-swamp"})
        {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        line (.getBytes (str (report-line "acct_caseypersonalaaaaaaaaaaaaa" stp [choir]) "\n") "UTF-8")]
    (try
      (exchange foreign line false)
      (exchange served line false)
      (exchange served (.getBytes (apply str (repeat 1048577 "a")) "UTF-8") true)
      (let [log (str *log*)]
        (is (str/includes? log "refused peer") "the scan reads the server's log")
        (doseq [s ["c_choir" "Choir" "acct_" "stp_" "cal_" "1111" "google-calendar" "aaaa"]]
          (is (not (str/includes? log s)) s)))
      (finally
        (setup/stop-server! served)
        (setup/stop-server! foreign)
        (setup/stop! reg)))))

(defmethod store/command ::hold-writer [_ {:keys [^CountDownLatch held ^CountDownLatch release]}]
  (.countDown held)
  (.await release)
  nil)

(deftest a-report-being-published-is-neither-superseded-nor-failed
  (let [reg (registry)
        {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        ended (subscription reg "casey" stp)
        held (CountDownLatch. 1)
        release (CountDownLatch. 1)
        writer (store/submit! *store* {:command ::hold-writer :held held :release release})]
    (try
      (.await held)
      (let [answer (future (setup/report! reg (.getBytes (report-line "acct_caseypersonalaaaaaaaaaaaaa" stp [choir]) "UTF-8")))]
        (loop [tries 200]
          (when (and (pos? tries) (nil? (setup/authorize-setup reg {:member "casey" :account-id "acct_caseypersonalaaaaaaaaaaaaa"
                                                                     :definition-id (casey-definition "id") :setup stp})))
            (Thread/sleep 10)
            (recur (dec tries))))
        (is (= {:state "open"} (setup/session reg "casey" stp)) "a held session still shows open")
        (is (false? (setup/fail! reg stp "start_refused")))
        (let [{next-stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")]
          (is (some? next-stp) "a new session opens beside it"))
        (.countDown release)
        (is (= {"v" 1 "ok" true "state" "reported" "count" 1} (deref answer 5000 ::waiting)))
        (is (= "reported" (:state (deref ended 1000 ::waiting))) "the subscriber hears only the publication"))
      (finally
        (.countDown release)
        (deref writer 5000 nil)
        (setup/stop! reg)))))

(deftest a-session-dropped-as-it-ends-tells-its-subscribers-once
  (let [now (atom (Instant/parse "2026-12-22T10:00:00Z"))
        reg (registry {:clock #(deref now) :max-sessions 1})
        heard (atom [])
        listen! #(setup/subscribe! reg "casey" % (fn [v] (swap! heard conj [% v])))]
    (try
      (let [{a :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
            _ (listen! a)
            {b :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")]
        (is (some? b) "the new session takes the only place")
        (is (nil? (setup/session reg "casey" a)) "the superseded session is dropped")
        (is (= [[a {:state "failed" :failure "superseded"}]] @heard))
        (listen! b)
        (reset! now (Instant/parse "2026-12-22T10:05:00Z"))
        (is (some? (:setup (setup/open! reg "casey" "acct_caseysharedaaaaaaaaaaaaaaa")))
            "an expired session the timer has not reached makes room")
        (is (= [[a {:state "failed" :failure "superseded"}] [b {:state "expired"}]] @heard))
        (is (empty? @(:watchers reg))))
      (finally
        (setup/stop! reg)))))

(deftest cancelled-and-ended-subscriptions-leave-no-watchers
  (let [reg (registry)]
    (try
      (dotimes [_ 5]
        (let [{stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
              cancel (setup/subscribe! reg "casey" stp (fn [_]))]
          (setup/fail! reg stp "start_refused")
          (cancel)
          (cancel)))
      (let [called (atom 0)
            {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
            cancel (setup/subscribe! reg "casey" stp (fn [_] (swap! called inc)))]
        (cancel)
        (cancel)
        (is (true? (setup/fail! reg stp "start_refused")))
        (is (zero? @called) "a cancelled subscriber is not called when the session ends"))
      (is (= {} @(:watchers reg)))
      (finally
        (setup/stop! reg)))))

(deftest a-throwing-subscriber-reaches-no-other-and-the-report-is-answered
  (let [reg (registry)
        server (start! reg "setup.sock" {})
        {stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
        _ (setup/subscribe! reg "casey" stp (fn [_] (throw (java.io.IOException. "picker-stream-sentinel"))))
        other (subscription reg "casey" stp)
        line (.getBytes (str (report-line "acct_caseypersonalaaaaaaaaaaaaa" stp [choir]) "\n") "UTF-8")]
    (try
      (is (= [{:v 1 :ok true :state "reported" :count 1}] (exchange server line false)))
      (is (= "reported" (:state (deref other 1000 ::waiting))))
      (let [{failed :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
            _ (setup/subscribe! reg "casey" failed (fn [_] (throw (java.io.IOException. "picker-stream-sentinel"))))
            after (subscription reg "casey" failed)]
        (is (true? (setup/fail! reg failed "swamp_unavailable")))
        (is (= {:state "failed" :failure "swamp_unavailable"} (deref after 1000 ::waiting))))
      (let [log (str *log*)]
        (is (str/includes? log "subscriber failed: IOException"))
        (is (not (str/includes? log "sentinel"))))
      (finally
        (setup/stop-server! server)
        (setup/stop! reg)))))

(deftest selection-gate-serializes-open-without-blocking-report-or-other-links
  (let [now (atom (Instant/parse "2026-12-23T10:00:00Z"))
        reg (registry {:clock #(deref now) :max-sessions 4})
        acct "acct_caseypersonalaaaaaaaaaaaaa"
        other "acct_caseysharedaaaaaaaaaaaaaaa"]
    (try
      (let [{stp1 :setup} (setup/open! reg "casey" acct)
            _ (is (= {"v" 1 "ok" true "state" "reported" "count" 1}
                     (setup/report! reg (.getBytes (report-line acct stp1 [choir]) "UTF-8"))))
            {other-open :setup} (setup/open! reg "casey" other)
            {:keys [resolve unlock!]} (setup/selection-gate reg "casey" acct stp1)]
        (try
          (is (= :reported (:status (resolve))))
          (let [open-same (future (setup/open! reg "casey" acct))
                report-other (future (setup/report! reg (.getBytes (report-line other other-open [choir]) "UTF-8")))
                open-other (future (setup/open! reg "viki" "acct_vikinewaaaaaaaaaaaaaaaaaaa"))]
            (is (= {"v" 1 "ok" true "state" "reported" "count" 1}
                   (deref report-other 2000 nil))
                "report! completes without deadlocking on another link's selection gate")
            (is (some? (:setup (deref open-other 2000 nil)))
                "another link opens without waiting on a different account's selection gate")
            (is (= ::blocked (deref open-same 80 ::blocked))
                "opening a newer session for the same link waits while the selection gate is held")
            (unlock!)
            (let [{stp2 :setup} (deref open-same 2000 nil)]
              (is (some? stp2) "same-link open completes immediately once selection gate unlocks")
              (is (= {:status :superseded} (setup/submission-session reg "casey" acct stp1)))
              (setup/fail! reg stp2 "start_refused")
              (swap! (:sessions reg) dissoc stp2)
              (is (= {:status :superseded} (setup/submission-session reg "casey" acct stp1))
                  "a superseded session stays superseded even if the newer session is later dropped")))
          (finally
            (unlock!))))
      (finally
        (setup/stop! reg)))))

(ns t3-dots-bridge.push
  "Web Push to the phone's UnifiedPush endpoints: when to push, the RFC 8291
  encrypted body, the RFC 8292 VAPID header, and the push thread.

  The phone is away while no connection is present, that is foreground. Each
  push-worthy event of a chat is noted in the store transaction that stores
  it. The store's `kv` keeps, so a restart neither repeats nor loses a push:

  | Key | Value |
  |-----|-------|
  | `push:subscriptions` | Up to [[max-subscriptions]] `{:endpoint :p256dh :auth}`, oldest first. |
  | `push:seen` | The highest seq the phone has seen. |
  | `push:sent:<chat>` | The seq of the latest push of the chat a push server took. |
  | `push:pending:<chat>` | `{:latest :count}`: the newest push-worthy event of the chat noted while the phone was away, and how many were noted. |
  | `push:approval:<id>` | `{:chat :summary}`: approval request `id`, noted while the phone was away and not pushed yet. |

  A chat owes a push while the phone is away and its latest pending seq is
  above both `push:seen` and its `push:sent`. The first event starts a
  [[debounce-ms]] wait; after a push, the chat's next one waits until
  [[interval-ms]] after it. Each push replaces the chat's undelivered one at
  the push server through its `Topic`.

  An approval request is pushed on its own, once, [[debounce-ms]] after it
  is noted, under a `Topic` of its own, while `:approval-state` says it is
  pending. It is checked before each try, and the bridge forgets it with
  [[approval-closed!]] once it closes.

  One thread sends, never under the store lock, so a slow push server holds up
  neither T3 nor the phone. Each subscription holds at most one queued push
  per chat and per approval; a newer one replaces it."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.string :as str]
            [t3-dots-bridge.store :as store])
  (:import [java.net URI]
           [java.nio ByteBuffer]
           [java.security KeyFactory KeyPairGenerator SecureRandom Signature]
           [java.security.spec ECGenParameterSpec PKCS8EncodedKeySpec X509EncodedKeySpec]
           [java.time Instant]
           [java.time.format DateTimeFormatter]
           [java.util Arrays Base64]
           [javax.crypto Cipher KeyAgreement Mac]
           [javax.crypto.spec GCMParameterSpec SecretKeySpec]))

(def max-subscriptions 4)
(def debounce-ms 3000)
(def interval-ms 60000)
(def ttl-s 43200)

(def ^:private retry-ms
  "The waits after each failed attempt; the last repeats until the TTL runs out."
  [5000 30000 120000 600000])

(def ^:private jwt-life-s (* 12 3600))

;; Bytes and keys

(defn- b64e ^String [^bytes bs] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) bs))
(defn- b64d ^bytes [s] (.decode (Base64/getUrlDecoder) (str s)))
(defn- concat-bytes ^bytes [& arrays] (byte-array (mapcat seq arrays)))
(defn- utf8 ^bytes [^String s] (.getBytes s "UTF-8"))

(def ^:private spki-prefix
  "The DER head of a P-256 public key in X.509 form; the 65-byte uncompressed point follows it."
  (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16))
                   (partition 2 "3059301306072a8648ce3d020106082a8648ce3d030107034200"))))

(defn- public-key
  "The P-256 public key of the raw 65-byte uncompressed point `raw`."
  [^bytes raw]
  (.generatePublic (KeyFactory/getInstance "EC") (X509EncodedKeySpec. (concat-bytes spki-prefix raw))))

(defn- raw-public ^bytes [key]
  (let [der ^bytes (.getEncoded key) n (alength der)]
    (Arrays/copyOfRange der (- n 65) n)))

(defn- generate-key-pair
  "A new P-256 key pair: `{:private PrivateKey :public raw-point}`."
  []
  (let [pair (.generateKeyPair (doto (KeyPairGenerator/getInstance "EC") (.initialize (ECGenParameterSpec. "secp256r1"))))]
    {:private (.getPrivate pair) :public (raw-public (.getPublic pair))}))

(defn- random-bytes ^bytes [n]
  (let [bs (byte-array n)] (.nextBytes (SecureRandom.) bs) bs))

;; RFC 8291: one aes128gcm record

(defn- hmac ^bytes [^bytes k ^bytes m]
  (.doFinal (doto (Mac/getInstance "HmacSHA256") (.init (SecretKeySpec. k "HmacSHA256"))) m))

(defn- hkdf
  "HKDF-SHA256 of at most 32 bytes: extract, then one expand block."
  ^bytes [salt ikm info n]
  (Arrays/copyOf (hmac (hmac salt ikm) (concat-bytes info (byte-array [1]))) (int n)))

(defn encrypt
  "Return the aes128gcm HTTP body (RFC 8291, RFC 8188) of `plaintext` for the
  subscription whose public key is the raw point `p256dh` and whose secret is
  `auth`, as one record without padding. `salt` and the sender's `key-pair`
  (`{:private :public}`) are fresh unless given."
  ([plaintext p256dh auth] (encrypt plaintext p256dh auth {}))
  ([^bytes plaintext ^bytes p256dh ^bytes auth {:keys [salt key-pair]}]
   (let [salt (or salt (random-bytes 16))
         {as-private :private as-public :public} (or key-pair (generate-key-pair))
         ecdh (.generateSecret (doto (KeyAgreement/getInstance "ECDH")
                                 (.init as-private)
                                 (.doPhase (public-key p256dh) true)))
         ikm (hkdf auth ecdh (concat-bytes (utf8 "WebPush: info\u0000") p256dh as-public) 32)
         cek (hkdf salt ikm (utf8 "Content-Encoding: aes128gcm\u0000") 16)
         nonce (hkdf salt ikm (utf8 "Content-Encoding: nonce\u0000") 12)
         cipher (doto (Cipher/getInstance "AES/GCM/NoPadding")
                  (.init Cipher/ENCRYPT_MODE (SecretKeySpec. cek "AES") (GCMParameterSpec. 128 nonce)))]
     (concat-bytes salt (.array (.putInt (ByteBuffer/allocate 4) 4096)) (byte-array [65]) as-public
                   (.doFinal cipher (concat-bytes plaintext (byte-array [2])))))))

;; RFC 8292: VAPID

(defn- audience [endpoint]
  (let [uri (URI. endpoint)] (str (.getScheme uri) "://" (.getRawAuthority uri))))

(defn- jwt
  "The ES256 JWT for push service `aud`, signed with `private`, valid until `exp` (epoch seconds)."
  [private aud sub exp]
  (let [signing (str (b64e (utf8 (json/generate-string {:typ "JWT" :alg "ES256"}))) "."
                     (b64e (utf8 (json/generate-string {:aud aud :exp exp :sub sub}))))
        signature (.sign (doto (Signature/getInstance "SHA256withECDSAinP1363Format")
                           (.initSign private)
                           (.update (utf8 signing))))]
    (str signing "." (b64e signature))))

(defn- vapid-header
  "The `Authorization` header for `endpoint`. A JWT is kept per audience until an hour before it expires."
  [{:keys [vapid subject now jwts]} endpoint]
  (let [aud (audience endpoint)
        now-s (quot (now) 1000)
        {:keys [token]} (get (swap! jwts (fn [cache]
                                           (if (< now-s (- (get-in cache [aud :exp] 0) 3600))
                                             cache
                                             (let [exp (+ now-s jwt-life-s)]
                                               (assoc cache aud {:exp exp :token (jwt (:private vapid) aud subject exp)})))))
                             aud)]
    (str "vapid t=" token ", k=" (b64e (:public vapid)))))

(defn- vapid-keys!
  "The bridge's VAPID key pair from `vapid.json` in `state-dir`, generated
  there once, mode 0600, on first use."
  [state-dir]
  (let [path (fs/path state-dir "vapid.json")]
    (when-not (fs/exists? path)
      (let [{:keys [private public]} (generate-key-pair)
            part (fs/path state-dir (str ".vapid-" (random-uuid)))]
        (fs/create-file part {:posix-file-permissions "rw-------"})
        (try
          (spit (str part) (json/generate-string {:private (b64e (.getEncoded private)) :public (b64e public)}))
          (fs/move part path {:atomic-move true})
          (finally (fs/delete-if-exists part)))))
    (let [{:keys [private public]} (json/parse-string (slurp (str path)) true)]
      {:private (.generatePrivate (KeyFactory/getInstance "EC") (PKCS8EncodedKeySpec. (b64d private)))
       :public (b64d public)})))

(defn vapid-public
  "The bridge's VAPID public key, base64url without padding, for `welcome`."
  [pusher]
  (b64e (:public (:vapid pusher))))

;; Durable state

(def ^:private subscriptions-key "push:subscriptions")
(def ^:private seen-key "push:seen")
(defn- sent-key [chat] (str "push:sent:" chat))
(defn- pending-key [chat] (str "push:pending:" chat))
(def ^:private approval-prefix "push:approval:")
(defn- approval-key [id] (str approval-prefix id))

(defn- subscriptions [store] (store/kv store subscriptions-key []))

(defn- valid-subscription?
  "Whether `p256dh` is a P-256 point and `auth` a 16-byte secret, both base64url."
  [{:keys [p256dh auth]}]
  (try
    (let [point (b64d p256dh)]
      (and (= 65 (alength point)) (some? (public-key point)) (= 16 (alength (b64d auth)))))
    (catch Exception _ false)))

(defn register!
  "Keep subscription `{:endpoint :p256dh :auth}`, replacing one with its
  endpoint, and drop the oldest beyond [[max-subscriptions]]. Return false,
  keeping nothing, when its keys are broken."
  [{:keys [store]} {:keys [endpoint] :as subscription}]
  (boolean
   (when (valid-subscription? subscription)
     (store/transaction
      store
      #(store/kv-put! store subscriptions-key
                      (vec (take-last max-subscriptions
                                      (conj (filterv (fn [s] (not= endpoint (:endpoint s))) (subscriptions store))
                                            (select-keys subscription [:endpoint :p256dh :auth]))))))
     true)))

(defn unregister!
  "Forget the subscription at `endpoint` and its queued pushes. An unknown endpoint is a no-op."
  [{:keys [store state]} endpoint]
  (store/transaction
   store
   #(store/kv-put! store subscriptions-key (not-empty (filterv (fn [s] (not= endpoint (:endpoint s))) (subscriptions store)))))
  (swap! state update :slots #(into {} (remove (fn [[[e _] _]] (= endpoint e))) %)))

(defn- approval-ids [store]
  (map #(subs % (count approval-prefix)) (store/kv-keys store approval-prefix)))

(defn seen!
  "Record that the phone has seen everything stored, inside the store
  transaction of what it was shown, and cancel every push that waits."
  [{:keys [store state chats]}]
  (store/kv-put! store seen-key (store/last-seq store))
  (doseq [chat chats] (store/kv-put! store (pending-key chat) nil))
  (doseq [id (approval-ids store)] (store/kv-put! store (approval-key id) nil))
  (swap! state assoc :due {} :slots {}))

(defn approval-closed!
  "Forget the push of approval request `id`, queued or waiting, now that it no longer waits for the
  user."
  [{:keys [store state]} id]
  (let [lane [:approval id]]
    (store/kv-put! store (approval-key id) nil)
    (swap! state #(-> %
                      (update :due dissoc lane)
                      (update :slots (fn [slots] (into {} (remove (fn [[[_ l] _]] (= lane l))) slots)))))))

(defn- schedule!
  "Start the wait of `chat` unless one runs: [[debounce-ms]] from now, and at least [[interval-ms]] after its last push."
  [{:keys [state now]} chat]
  (let [t (now)]
    (swap! state (fn [s]
                   (update-in s [:due chat] #(or % (max (+ t debounce-ms)
                                                        (+ (get-in s [:last chat] (- t interval-ms)) interval-ms))))))))

(defn- schedule-approval! [{:keys [state now]} id]
  (swap! state update-in [:due [:approval id]] #(or % (+ (now) debounce-ms))))

(defn note!
  "Note push-worthy event `summary`, `{:kind :id :seq :body}`, of `chat`,
  inside the store transaction that stores it: seen when the phone is
  present, else pending. An approval, `:kind` `approval`, is pending on its
  own, once per request `:id`."
  [{:keys [store present?] :as pusher} chat {:keys [kind id] :as summary}]
  (cond
    (present?) (store/kv-put! store seen-key (max (:seq summary) (store/kv store seen-key 0)))
    (= "approval" kind) (when-not (store/kv store (approval-key id))
                          (store/kv-put! store (approval-key id) {:chat chat :summary summary})
                          (schedule-approval! pusher id))
    :else (do (store/kv-put! store (pending-key chat)
                             (-> (store/kv store (pending-key chat) {:count 0})
                                 (update :count inc)
                                 (assoc :latest summary)))
              (schedule! pusher chat))))

(defn- owed
  "The pending record of `chat` when it owes a push, else nil."
  [store chat]
  (let [{:keys [latest] :as pending} (store/kv store (pending-key chat))]
    (when (and latest (> (:seq latest) (max (store/kv store seen-key 0) (store/kv store (sent-key chat) 0))))
      pending)))

;; The push thread

(defn- topic
  "The `Topic` of `chat`: up to 32 of `[A-Za-z0-9_-]`."
  [chat]
  (let [t (str/replace chat #"[^A-Za-z0-9_-]" "_")]
    (subs t 0 (min 32 (count t)))))

(defn- approval-topic
  "The `Topic` of approval request `id`: 32 characters of base64url of its SHA-256, so it never
  meets a chat's."
  [id]
  (subs (b64e (.digest (java.security.MessageDigest/getInstance "SHA-256") (utf8 (str "approval:" id)))) 0 32))

(defn- queue! [{:keys [store state]} lane slot]
  (swap! state update :slots into (for [sub (subscriptions store)] [[(:endpoint sub) lane] (assoc slot :sub sub)])))

(defn- fire-chat! [{:keys [store state present? payload] :as pusher} chat t]
  (when-let [{:keys [latest] :as pending} (and (not (present?)) (owed store chat))]
    (swap! state assoc-in [:last chat] t)
    (queue! pusher chat {:chat chat :seq (:seq latest) :plaintext (utf8 (payload chat pending))
                         :topic (topic chat) :urgency (if (= "clarify" (:kind latest)) "high" "normal")
                         :retry-at t :attempt 0 :expires (+ t (* 1000 ttl-s))})))

(defn- fire-approval!
  "Queue the push of approval request `id` while it is pending; wait while its state is unknown."
  [{:keys [store state present? payload approval-state] :as pusher} id t]
  (when-let [{:keys [chat summary]} (and (not (present?)) (store/kv store (approval-key id)))]
    (case (approval-state id)
      :pending (queue! pusher [:approval id]
                       {:chat chat :approval id :plaintext (utf8 (payload chat {:latest summary :count 1}))
                        :topic (approval-topic id) :urgency "high"
                        :retry-at t :attempt 0 :expires (+ t (* 1000 ttl-s))})
      :closed (approval-closed! pusher id)
      :unknown (swap! state assoc-in [:due [:approval id]] (+ t 1000)))))

(defn- fire-due!
  "Queue the push of every chat and approval whose wait is over and that still owes one, for every
  subscription."
  [{:keys [state now] :as pusher}]
  (let [t (now)]
    (doseq [[lane due] (:due @state) :when (<= due t)]
      (swap! state update :due dissoc lane)
      (if (vector? lane)
        (fire-approval! pusher (second lane) t)
        (fire-chat! pusher lane t)))))

(defn- post!
  "POST the push in `slot` to its subscription. Return the HTTP response."
  [{:keys [now] :as pusher} {{:keys [endpoint p256dh auth]} :sub :keys [topic plaintext urgency expires]}]
  (http/post endpoint
             {:headers {"content-type" "application/octet-stream"
                        "content-encoding" "aes128gcm"
                        "ttl" (str (max 0 (quot (- expires (now)) 1000)))
                        "topic" topic
                        "urgency" urgency
                        "authorization" (vapid-header pusher endpoint)}
              :body (encrypt plaintext (b64d p256dh) (b64d auth))
              :throw false
              :timeout 10000}))

(defn- retry-after-ms
  "The wait a `Retry-After` header value asks for: seconds or an HTTP date. Nil when it is neither."
  [v]
  (when v
    (or (some-> (parse-long (str/trim v)) (* 1000) (max 0))
        (try (max 0 (- (.toEpochMilli (Instant/from (.parse DateTimeFormatter/RFC_1123_DATE_TIME v)))
                       (System/currentTimeMillis)))
             (catch Exception _ nil)))))

(defn- errno [{:keys [body]}]
  (try (:errno (json/parse-string (str body) true)) (catch Exception _ nil)))

(defn- outcome
  "What to do after `response` to a push, or its transport failure `{:error e}`:
  `:sent`, `:gone`, `:dropped` or `:retry`."
  [{:keys [status error]}]
  (cond
    error :retry
    (<= 200 status 299) :sent
    (#{401 403 404 410} status) :gone
    (or (= 429 status) (<= 500 status 599)) :retry
    :else :dropped))

(defn- done!
  "Forget the push in `slot`, queued under `k`, unless a newer push replaced it there."
  [{:keys [state]} k slot]
  (swap! state update :slots #(if (identical? slot (get % k)) (dissoc % k) %)))

(defn- retry!
  "Wait before trying the push in `slot`, queued under `k`, again after `response`
  or its failure `{:error e}`, unless a newer push replaced it there. Forget it
  when the wait ends after it expires."
  [{:keys [state now log] :as pusher} k {:keys [attempt expires] :as slot} response]
  (let [wait (or (retry-after-ms (get-in response [:headers "retry-after"]))
                 (when (and (= 503 (:status response)) (= 202 (errno response))) 0)
                 (get retry-ms attempt (peek retry-ms)))
        at (+ (now) wait)]
    (log "Push failed," (if-let [e (:error response)] (str (.getName (class e)) " " (ex-message e)) (str "HTTP " (:status response)))
         "- retrying in" (quot wait 1000) "s")
    (if (> at expires)
      (done! pusher k slot)
      (swap! state update :slots #(if (identical? slot (get % k))
                                    (assoc % k (assoc slot :attempt (inc attempt) :retry-at at))
                                    %)))))

(defn- settle!
  "Act on `response` to the push in `slot`, queued under `k`, or on its failure `{:error e}`."
  [{:keys [store log] :as pusher} k {:keys [sub chat approval] :as slot} response]
  (case (outcome response)
    :sent (do (store/transaction store #(if approval
                                          (store/kv-put! store (approval-key approval) nil)
                                          (store/kv-put! store (sent-key chat) (max (:seq slot) (store/kv store (sent-key chat) 0)))))
              (done! pusher k slot))
    :gone (do (log "Push endpoint gone, HTTP" (:status response) "- dropping it:" (:endpoint sub))
              (unregister! pusher (:endpoint sub)))
    :dropped (do (log "Push refused, HTTP" (:status response) "errno" (errno response) "- dropping it")
                 (done! pusher k slot))
    :retry (retry! pusher k slot response)))

(defn- send-ready!
  "Try every push whose retry time has come, but an approval's only while it is
  pending. Whatever happens to one, it waits for its next try and the others
  still go."
  [{:keys [state now approval-state] :as pusher}]
  (doseq [[k {:keys [approval] :as slot}] (:slots @state) :when (<= (:retry-at slot) (now))]
    (try
      (case (if approval (approval-state approval) :pending)
        :pending (settle! pusher k slot (try (post! pusher slot) (catch Exception e {:error e})))
        :closed (approval-closed! pusher approval)
        :unknown (swap! state update :slots #(if (identical? slot (get % k))
                                               (assoc % k (assoc slot :retry-at (+ (now) 1000)))
                                               %)))
      (catch Exception e (retry! pusher k slot {:error e})))))

(defn- run-thread! [{:keys [running log] :as pusher}]
  (while @running
    (try
      (fire-due! pusher)
      (send-ready! pusher)
      (catch Exception e (log "Push thread failed:" (ex-message e))))
    (Thread/sleep 100)))

(defn start!
  "Start pushing. Return the pusher; stop it with [[stop!]].

  | Key | Meaning |
  |-----|---------|
  | `:store`, `:state-dir` | The bridge's store and state directory, which keeps `vapid.json`. |
  | `:subject` | The VAPID `sub`, a `mailto:` or `https:` URI. |
  | `:chats` | The chats that may push. |
  | `:present?` | Returns true while some phone connection is present. |
  | `:approval-state` | `(approval-state id)` returns `:pending` while approval request `id` waits for the user, `:closed` once it does not, and `:unknown` until the bridge knows. |
  | `:payload` | `(payload chat pending)` returns the plaintext JSON of a push. |
  | `:now`, `:log` | Clock in epoch ms and logger. |"
  [{:keys [store state-dir chats] :as opts}]
  (let [pusher (assoc opts
                      :vapid (vapid-keys! state-dir)
                      :state (atom {:due {} :last {} :slots {}})
                      :jwts (atom {})
                      :running (atom true))]
    (doseq [chat chats :when (owed store chat)]
      (schedule! pusher chat))
    (doseq [id (approval-ids store)]
      (schedule-approval! pusher id))
    (assoc pusher :thread (future (run-thread! pusher)))))

(defn stop!
  "Stop the push thread, waiting for a push in progress."
  [{:keys [running thread]}]
  (reset! running false)
  (deref thread 15000 nil))

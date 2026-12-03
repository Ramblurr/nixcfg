(ns nixcfg.land.core
  "What `land` decides without effects: submission ids, the latest attempt of a branch in the land
  queue's ledger, and the lines that report it."
  (:require
   [clojure.string :as str]))

(def sides
  "The repositories of a landing, in the order the queue names them."
  [:public :private])

(def open-states #{"queued" "landing" "parked"})

(def ended-states #{"rejected" "withdrawn"})

(defn slug
  "Returns `branch` as a part of a submission id: lowercase letters, digits, `.`, `_` and `-`, at most
  40 characters, `branch` when nothing is left."
  [branch]
  (let [clean #(-> % (str/replace #"[^a-z0-9._-]+" "-") (str/replace #"^[-._]+|[-._]+$" ""))
        s     (clean (str/lower-case branch))
        s     (clean (subs s 0 (min 40 (count s))))]
    (if (str/blank? s) "branch" s)))

(defn- sha256-hex [^String s]
  (let [digest (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(defn land-id
  "Returns the id of the landing of `tips`, `{side oid}` with full OIDs, on `branch`:
  `land-<slug>-<hash>`, where hash is the first 12 hex digits of the SHA-256 of one `side=oid` line
  for each side of `tips`, public first. The same sides and tips always give the same id."
  [branch tips]
  (let [text (apply str (for [side sides :when (tips side)] (str (name side) "=" (tips side) "\n")))]
    (str "land-" (slug branch) "-" (subs (sha256-hex text) 0 12))))

(defn- base-id
  "Returns the land id in `id` when `id` has the form of an id `land` makes for `branch`, or nil."
  [branch id]
  (second (re-matches (re-pattern (str "(land-\\Q" (slug branch) "\\E-[0-9a-f]{12})(?:-r\\d+)?")) id)))

(defn- land-made?
  "Returns whether `id` has the form of an id `land` makes for `branch`: `land-<slug>-<hash>`, then
  `-r<n>` for a retry."
  [branch id]
  (some? (base-id branch id)))

(defn retry-id
  "Returns the id of the next retry of the tips of attempt `s` on `branch`: its land id, then `-r` and
  one more than the highest retry number of that id in `ledger`, archived ids included."
  [ledger branch s]
  (let [base (land-id branch (:tips s))
        re   (re-pattern (str "\\Q" base "\\E-r(\\d+)"))
        n    (transduce (keep #(some-> (re-matches re %) second parse-long)) max 0 (:ids ledger))]
    (str base "-r" (inc n))))

(defn submit-input
  "Returns the submit input that lands `branch` on each side of `tips` for `by`."
  [id by branch tips]
  (into {:id id :by by} (for [side sides :when (tips side)] [side branch])))

(defn submission
  "Returns the submission of `ledger` with `id`, or nil."
  [ledger id]
  (some #(when (= id (:id %)) %) (:submissions ledger)))

(defn submitter
  "Returns who submits `id` to the queue: whoever submission `id` of `ledger` names, since the queue
  takes an id again only from them, or `by` for a new id."
  [ledger id by]
  (or (:by (submission ledger id)) by))

(defn t3-label
  "Returns the `by` label of T3 thread `thread`, `t3 <thread>`, or nil when `thread`, trimmed, is not
  one run of non-whitespace characters."
  [thread]
  (let [thread (str/trim (str thread))]
    (when (re-matches #"\S+" thread) (str "t3 " thread))))

(defn tips
  "Returns `{side oid}`, the tips submission `s` recorded."
  [s]
  (into {} (for [side sides :let [tip (get-in s [side :tip])] :when tip] [side tip])))

(defn- lander?
  "Returns whether `by` names someone `land` submits for: Casey, or a T3 thread."
  [by]
  (or (= "casey" by) (some? (re-matches #"t3 \S+" (str by)))))

(defn- of-branch? [by branch s]
  (let [named (keep #(get-in s [% :branch]) sides)]
    (and (seq named) (every? #{branch} named)
         (or (= by (:by s)) (= "casey" (:by s)) (and (lander? (:by s)) (land-made? branch (:id s)))))))

(defn- subsets [heads]
  (for [chosen [[:public] [:private] [:public :private]]
        :when (every? heads chosen)]
    (select-keys heads chosen)))

(defn- archived-attempt? [branch heads id]
  (when-let [base (base-id branch id)]
    (some #(= base (land-id branch %)) (subsets heads))))

(defn latest-attempt
  "Returns the latest attempt to land `branch` in `ledger`, newest id first: `{:submission s}` for a
  kept submission whose branches are all `branch` and that `by` or Casey made, or that `land` made for
  a T3 thread, `{:archived id}` for an archived id that `land` made from tips of `heads`, `{side oid}`, or
  nil."
  [ledger by branch heads]
  (let [kept (into {} (map (juxt :id identity)) (:submissions ledger))]
    (some (fn [id]
            (if-let [s (kept id)]
              (when (of-branch? by branch s) {:submission (assoc s :tips (tips s))})
              (when (archived-attempt? branch heads id) {:archived id})))
          (reverse (:ids ledger)))))

(defn names-its-tips?
  "Returns whether the id of submission `s`, which `land` made for `branch`, is the land id of the
  tips `s` recorded."
  [branch s]
  (= (base-id branch (:id s)) (land-id branch (tips s))))

(defn same-tips?
  "Returns whether each side that submission `s` holds is still at its recorded tip in `heads`."
  [s heads]
  (every? (fn [[side tip]] (= tip (heads side))) (:tips s)))

(defn moved
  "Returns, for each side where the tips the queue recorded for `s` differ from `wanted`,
  `[side recorded wanted]`."
  [s wanted]
  (for [side sides
        :let [recorded (get-in s [side :tip])]
        :when (not= recorded (wanted side))]
    [side recorded (wanted side)]))

(defn short-sha [sha] (subs sha 0 (min 12 (count sha))))

(defn plural [n word] (str n " " word (when (not= 1 n) "s")))

(defn commit-line [{:keys [sha date subject]}]
  (str (short-sha sha) " " date " " subject))

(defn landed-lines
  "Returns, as label and text pairs, what each main gained when submission `s` landed."
  [s]
  (for [side  sides
        :let  [label   (name side)
               commits (get-in s [:landedCommits side])
               landed  (get-in s [:landed side])
               newest  (:newest commits)
               more    (when (:count commits) (- (:count commits) (count newest)))]
        :when (or (seq newest) (and (nil? commits) (get s side)))
        line  (cond (seq newest) (cond-> (mapv #(vector label (commit-line %)) newest)
                                   (and more (pos? more)) (conj [label (str "and " (plural more "older commit"))]))
                    landed       [[label (str "main at " (short-sha landed))]])]
    line))

(defn pause-text
  "Returns why the queue of `ledger` is paused, by whom, or nil."
  [ledger]
  (when-let [{:keys [reason detail by]} (get-in ledger [:queue :paused])]
    (str reason (when (seq by) (str " by " by)) (when (seq detail) (str ": " detail)))))

(ns nixcfg.tower.derive
  "Works out the state tower pushes from the raw reads of one tick. Pure.")

(def activating
  "The actions after which a machine runs or boots the deployed system."
  #{"switch" "boot" "rollback"})

(defn deployed-runs
  "Returns, of `runs` in time order, the newest succeeded run of each target that changed its system."
  [runs]
  (->> runs
       (filter #(and (= "succeeded" (:outcome %)) (activating (:action %))))
       (reduce #(assoc %1 (:target %2) %2) {})
       vals
       (sort-by :target)))

(defn thread-id
  "Returns the T3 thread id that deployer label `label` names, or nil."
  [label]
  (second (re-find #"^t3 ([0-9a-f-]{36})$" (str label))))

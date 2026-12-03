(ns nixcfg.tower.sources-test
  (:require
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.sources :as sources])
  (:import
   [java.time Instant]))

(def ^:private approval
  {:kind "approval" :submission "s1" :since "2026-12-03T10:00:00Z" :declined false :codeHash "ab12"})

(deftest ledger-leaves-out-the-outbox-and-code-hashes
  (let [attrs {:queue       {:paused nil}
               :submissions [{:id "s1" :by "casey" :state "queued" :public {:branch "b" :tip "t" :commits {:count 2}}}]
               :hosts       [{:name "addams" :hold {:since "2026-12-03T10:00:00Z" :reasons [approval]} :owed nil
                              :log [{:event "held"}]}]
               :outbox      [{:id "notice:1" :payload {:body "approve <code>" :code "k7m2p9"}}]
               :ids         ["s1"]}]
    (is (= {:queue       {:paused nil}
            :submissions [{:id "s1" :by "casey" :state "queued" :public {:branch "b" :count 2} :private nil}]
            :hosts       [{:name "addams" :owed nil
                           :hold {:since "2026-12-03T10:00:00Z" :reasons [(dissoc approval :codeHash)]}}]}
           (sources/ledger attrs)))))

(deftest recorded-snapshots-hold-no-outbox-or-code
  (doseq [f (fixtures/snapshot-files)]
    (is (not-any? #(re-find % (slurp (str f))) [#"(?i)outbox" #"\"code\"" #"codeHash" #"\"token\""])
        (str f))))

(deftest a-failed-read-keeps-the-last-good-value
  (let [prev   (fixtures/snapshot "calm")
        closed "http://127.0.0.1:9"
        raw    (sources/tick! prev {:serve closed :runner closed :repo "/nonexistent" :public "/nonexistent"
                                    :runtime-dir (str (fs/create-temp-dir)) :t3 "false"}
                              (Instant/parse (:at prev)))]
    (is (= (select-keys prev [:ledger :runs :deploys :runner :main :git :inventory])
           (select-keys raw [:ledger :runs :deploys :runner :main :git :inventory])))
    (is (= {:serve  [false (get-in prev [:sources :serve :read-at])]
            :runner [false (get-in prev [:sources :runner :read-at])]}
           (update-vals (select-keys (:sources raw) [:serve :runner]) (juxt :ok? :read-at))))))

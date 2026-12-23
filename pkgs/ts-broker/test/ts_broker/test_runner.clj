(ns ts-broker.test-runner
  "Runs every test namespace of ts-broker."
  (:require
   [clojure.test :as t]
   [ts-broker.accounts-test]
   [ts-broker.authorize-socket-test]
   [ts-broker.authorize-test]
   [ts-broker.connect-test]
   [ts-broker.connector-test]
   [ts-broker.connectors-test]
   [ts-broker.connections-test]
   [ts-broker.coordinator-test]
   [ts-broker.discovery-test]
   [ts-broker.domain-test]
   [ts-broker.lib-test]
   [ts-broker.listener-test]
   [ts-broker.oauth-test]
   [ts-broker.picker-test]
   [ts-broker.runtime-test]
   [ts-broker.setup-test]
   [ts-broker.store-test]
   [ts-broker.ui-test]))

(defn run
  "Runs the tests and returns the number of failures and errors."
  []
  (let [{:keys [fail error]} (t/run-tests 'ts-broker.accounts-test 'ts-broker.authorize-socket-test 'ts-broker.authorize-test 'ts-broker.connect-test 'ts-broker.connector-test 'ts-broker.connectors-test 'ts-broker.connections-test 'ts-broker.coordinator-test 'ts-broker.discovery-test 'ts-broker.domain-test 'ts-broker.lib-test 'ts-broker.listener-test 'ts-broker.oauth-test 'ts-broker.picker-test 'ts-broker.runtime-test 'ts-broker.setup-test 'ts-broker.store-test 'ts-broker.ui-test)]
    (+ fail error)))

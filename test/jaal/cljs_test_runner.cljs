(ns jaal.cljs-test-runner
  "ClojureScript unit test runner targeting Node.js (zero npm dependencies)."
  (:require [cljs.test :as t :include-macros true]
            [jaal.analytics-test]
            [jaal.community-test]
            [jaal.connectivity-test]
            [jaal.csr-test]
            [jaal.dag-test]
            [jaal.disjoint-set-test]
            [jaal.flow-test]
            [jaal.generator-test]
            [jaal.internal.hll-test]
            [jaal.internal.pairing-heap-test]
            [jaal.internal.queue-test]
            [jaal.internal.rng-test]
            [jaal.io-render-test]
            [jaal.link-prediction-test]
            [jaal.matching-test]
            [jaal.model-test]
            [jaal.mst-test]
            [jaal.multi-test]
            [jaal.pathfinding-test]
            [jaal.property-test]
            [jaal.transform-test]
            [jaal.traversal-test]
            [jaal.traversal.implicit-test]
            [jaal.traversal.sort-test]))

(defmethod t/report [::t/default :end-run-tests]
  [{:keys [fail error]}]
  (when (pos? (+ fail error))
    (js/process.exit 1)))

(defn -main
  "Runs all Jaal unit test namespaces under Node.js."
  [& _]
  (t/run-tests 'jaal.analytics-test
               'jaal.community-test
               'jaal.connectivity-test
               'jaal.csr-test
               'jaal.dag-test
               'jaal.disjoint-set-test
               'jaal.flow-test
               'jaal.generator-test
               'jaal.internal.hll-test
               'jaal.internal.pairing-heap-test
               'jaal.internal.queue-test
               'jaal.internal.rng-test
               'jaal.io-render-test
               'jaal.link-prediction-test
               'jaal.matching-test
               'jaal.model-test
               'jaal.mst-test
               'jaal.multi-test
               'jaal.pathfinding-test
               'jaal.property-test
               'jaal.transform-test
               'jaal.traversal-test
               'jaal.traversal.implicit-test
               'jaal.traversal.sort-test))

(set! *main-cli-fn* -main)

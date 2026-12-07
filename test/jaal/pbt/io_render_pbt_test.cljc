(ns jaal.pbt.io-render-pbt-test
  "Property-based roundtrip tests for jaal.io.* and smoke invariants for
   jaal.render.*."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.io.edn :as io-edn]
            [jaal.io.graphml :as graphml]
            [jaal.io.json :as io-json]
            [jaal.io.list :as io-list]
            [jaal.io.matrix :as io-matrix]
            [jaal.io.tgf :as tgf]
            [jaal.pbt.generators :as g]
            [jaal.render.ascii :as ascii]
            [jaal.render.dot :as dot]
            [jaal.render.mermaid :as mermaid]))

(def ^:private gen-int-graph
  (gen/let [kind g/gen-graph-type
            n    (gen/choose 0 10)
            e    (gen/choose 0 22)
            raw  (g/gen-graph-custom kind n e (gen/choose 1 50))]
    ;; Keep node data nil so all text formats compare cleanly
    (reduce (fn [gr u] (jaal/add-node gr u nil)) raw (jaal/nodes raw))))

(defspec edn-roundtrip-is-exact 100
  (prop/for-all [gr g/gen-graph]
    (= gr (io-edn/parse (io-edn/serialize gr)))))

(defspec adjacency-list-and-matrix-roundtrips-are-exact 80
  (prop/for-all [gr gen-int-graph]
    (let [nodes (vec (sort (jaal/nodes gr)))
          g-al  (io-list/parse-adjacency-list (:kind gr)
                                              (io-list/serialize-adjacency-list gr {:weighted? true}))
          g-mat (io-matrix/parse (:kind gr)
                                 (io-matrix/serialize gr {:nodes nodes})
                                 {:nodes nodes})]
      (and (= gr g-al)
           (= gr g-mat)))))

(defspec json-adapters-all-roundtrip-exactly 80
  (prop/for-all [gr gen-int-graph]
    (let [k (:kind gr)]
      (and (= gr (io-json/from-d3 k (io-json/to-d3 gr)))
           (= gr (io-json/from-cytoscape k (io-json/to-cytoscape gr)))
           (= gr (io-json/from-networkx (io-json/to-networkx gr)))))))

(defspec tgf-and-graphml-roundtrips-are-exact 80
  (prop/for-all [gr gen-int-graph]
    (and (= gr (tgf/parse (:kind gr) (tgf/serialize gr)))
         (= gr (graphml/parse (graphml/serialize gr))))))

(defspec renderers-produce-valid-strings-for-all-graphs 60
  (prop/for-all [gr g/gen-graph]
    (and (string? (dot/to-dot gr))
         (string? (mermaid/to-mermaid gr))
         (string? (ascii/graph->ascii gr)))))

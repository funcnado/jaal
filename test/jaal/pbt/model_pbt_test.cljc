(ns jaal.pbt.model-pbt-test
  "Property-based tests for jaal.model invariants, matching Yog's model_pbt_test."
  (:require [clojure.test :refer [deftest is]]
            #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]))

;; =============================================================================
;; Structural Invariants
;; =============================================================================

(defspec edge-count-consistency 100
  (prop/for-all [graph g/gen-graph]
    (let [out           (:out-edges graph)
          total-entries (reduce + 0 (map count (vals out)))
          expected      (if (jaal/directed? graph)
                          total-entries
                          (let [self-loops (count (filter (fn [[u nbrs]]
                                                            (contains? nbrs u))
                                                          out))]
                            (+ self-loops (quot (- total-entries self-loops) 2))))]
      (= (jaal/edge-count graph) expected))))

(defspec dual-adjacency-consistency 100
  (prop/for-all [graph g/gen-graph]
    (let [from-out (for [[u nbrs] (:out-edges graph)
                         [v w]    nbrs]
                     [u v w])
          from-in  (for [[v nbrs] (:in-edges graph)
                         [u w]    nbrs]
                     [u v w])]
      (= (set from-out) (set from-in)))))

(defspec undirected-symmetry 100
  (prop/for-all [graph g/gen-undirected-graph]
    (every? (fn [node]
              (= (jaal/successors graph node)
                 (jaal/predecessors graph node)))
            (jaal/nodes graph))))

(defspec undirected-neighbors-equal-successors 100
  (prop/for-all [graph g/gen-undirected-graph
                 node  (gen/choose 0 20)]
    (if (jaal/has-node? graph node)
      (= (jaal/neighbors graph node)
         (jaal/successors graph node))
      true)))

(defspec directed-neighbors-union-of-in-and-out 100
  (prop/for-all [graph g/gen-directed-graph]
    (every? (fn [node]
              (= (jaal/neighbors graph node)
                 (merge (jaal/predecessors graph node)
                        (jaal/successors graph node))))
            (jaal/nodes graph))))

(defspec transpose-involution 100
  (prop/for-all [graph g/gen-graph]
    (= graph (jaal/transpose (jaal/transpose graph)))))

;; =============================================================================
;; Mutation Invariants
;; =============================================================================

(defspec add-remove-edge-inverse-directed 100
  (prop/for-all [[graph [src dst weight]] (g/gen-graph-and-edge :directed)]
    (let [with-edge (jaal/add-edge graph src dst weight)
          removed   (jaal/remove-edge with-edge src dst)]
      (and (jaal/has-edge? with-edge src dst)
           (not (jaal/has-edge? removed src dst))))))

(defspec add-remove-edge-inverse-undirected 100
  (prop/for-all [[graph [src dst weight]] (g/gen-graph-and-edge :undirected)]
    (let [with-edge (jaal/add-edge graph src dst weight)
          removed   (jaal/remove-edge with-edge src dst)]
      (and (jaal/has-edge? with-edge src dst)
           (jaal/has-edge? with-edge dst src)
           (not (jaal/has-edge? removed src dst))
           (not (jaal/has-edge? removed dst src))))))

(defspec undirected-edge-removal-symmetry 100
  (prop/for-all [[graph [src dst weight]] (g/gen-graph-and-edge :undirected)]
    (if (= src dst)
      true
      (let [with-edge (jaal/add-edge graph src dst weight)
            removed   (jaal/remove-edge with-edge src dst)]
        (and (not (contains? (jaal/successors removed src) dst))
             (not (contains? (jaal/successors removed dst) src)))))))

(defspec remove-node-leaves-no-dangling-edges 100
  (prop/for-all [[graph [node _ _]] (g/gen-graph-and-edge :directed)]
    (let [g' (jaal/remove-node graph node)]
      (and (not (jaal/has-node? g' node))
           (not (contains? (:out-edges g') node))
           (not (contains? (:in-edges g') node))
           (every? #(not (contains? % node)) (vals (:out-edges g')))
           (every? #(not (contains? % node)) (vals (:in-edges g')))))))

;; =============================================================================
;; Edge Cases
;; =============================================================================

(deftest empty-graph-edge-count-test
  (let [d (jaal/directed)
        u (jaal/undirected)]
    (is (= 0 (jaal/edge-count d)))
    (is (= 0 (jaal/edge-count u)))
    (is (= 0 (jaal/order d)))
    (is (= 0 (jaal/order u)))))

(defspec self-loop-directed 100
  (prop/for-all [graph g/gen-directed-graph]
    (let [next-id (jaal/order graph)
          g'      (-> graph
                      (jaal/add-node next-id next-id)
                      (jaal/add-edge next-id next-id 10))]
      (and (jaal/has-edge? g' next-id next-id)
           (= 10 (jaal/edge-data g' next-id next-id))))))

(defspec self-loop-undirected 100
  (prop/for-all [graph g/gen-undirected-graph]
    (let [next-id (jaal/order graph)
          g'      (-> graph
                      (jaal/add-node next-id next-id)
                      (jaal/add-edge next-id next-id 10))]
      (and (>= (count (jaal/successors g' next-id)) 1)
           (= (inc (jaal/edge-count graph)) (jaal/edge-count g'))))))

(defspec multiple-edges-same-pair-overwrites 100
  (prop/for-all [[graph [src dst _]] (g/gen-graph-and-edge :directed)]
    (let [g1 (jaal/add-edge graph src dst 10)
          g2 (jaal/add-edge g1 src dst 20)]
      (and (= (jaal/edge-count g1) (jaal/edge-count g2))
           (= 20 (jaal/edge-data g2 src dst))))))

(defspec remove-nonexistent-edge-noop 100
  (prop/for-all [graph g/gen-graph]
    (let [next-id (jaal/order graph)
          removed (jaal/remove-edge graph next-id next-id)]
      (and (= (jaal/edge-count removed) (jaal/edge-count graph))
           (= (jaal/order removed) (jaal/order graph))))))

(defspec isolated-node-invariants 100
  (prop/for-all [graph g/gen-graph]
    (let [next-id (jaal/order graph)
          edges   (jaal/edge-count graph)
          g'      (jaal/add-node graph next-id next-id)]
      (and (= (inc next-id) (jaal/order g'))
           (= edges (jaal/edge-count g'))
           (empty? (jaal/successors g' next-id))
           (empty? (jaal/predecessors g' next-id))))))

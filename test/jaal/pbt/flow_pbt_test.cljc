(ns jaal.pbt.flow-pbt-test
  "Property-based tests for jaal.flow: Max-Flow (Edmonds-Karp, Dinic, Push-Relabel),
   Max-Flow Min-Cut theorem, Stoer-Wagner, Karger-Stein, Gomory-Hu Tree,
   Successive Shortest Path, and Network Simplex."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.flow :as flow]
            [jaal.pbt.generators :as g]
            [jaal.transform :as tx]
            [jaal.traversal :as t]))

;; =============================================================================
;; Helpers & Generators
;; =============================================================================

(defn- crossing-capacity
  [g s-side t-side]
  (reduce (fn [acc u]
            (reduce-kv (fn [a v cap]
                         (if (and (contains? t-side v) (not= u v) (pos? cap))
                           (+ a cap)
                           a))
                       acc
                       (get-in g [:out-edges u] {})))
          0
          s-side))

(defn- valid-flow-conservation?
  "Verifies net flow out of every node via `orig-out(u) - res-out(u)`."
  [orig-g {:keys [max-flow residual-graph source sink]}]
  (let [orig-out (fn [u]
                   (reduce-kv (fn [s v c] (if (and (not= u v) (pos? c)) (+ s c) s))
                              0
                              (get-in orig-g [:out-edges u] {})))
        res-out  (fn [u]
                   (reduce + 0 (vals (get-in residual-graph [:out-edges u] {}))))]
    (every? (fn [u]
              (let [net (- (orig-out u) (res-out u))]
                (cond
                  (= u source) (= net max-flow)
                  (= u sink)   (= net (- max-flow))
                  :else        (zero? net))))
            (jaal/nodes orig-g))))

(def ^:private gen-flow-network
  (gen/let [kind g/gen-graph-type
            n    (gen/choose 2 9)
            e    (gen/choose 0 22)
            gr   (g/gen-graph-custom kind n e (gen/choose 1 15))
            s    (gen/choose 0 (dec n))
            t    (gen/such-that #(not= % s) (gen/choose 0 (dec n)))]
    [gr s t]))

(def ^:private gen-small-undirected
  (gen/let [n  (gen/choose 2 7)
            e  (gen/choose 0 18)
            gr (g/gen-graph-custom :undirected n e (gen/choose 1 15))]
    gr))

(defn- gen-min-cost-network
  "Generates a directed capacitated network with balanced node demands and either
   non-negative costs (general directed) or signed costs on a DAG (no neg cycles)."
  [acyclic?]
  (gen/bind
   (gen/choose 2 7)
   (fn [n]
     (let [edge-gen (if acyclic?
                      (gen/let [u    (gen/choose 0 (- n 2))
                                v    (gen/choose (inc u) (dec n))
                                cap  (gen/choose 1 10)
                                cost (gen/choose -8 12)]
                        [u v {:capacity cap :cost cost}])
                      (gen/let [u    (gen/choose 0 (dec n))
                                v    (gen/such-that #(not= % u) (gen/choose 0 (dec n)))
                                cap  (gen/choose 1 10)
                                cost (gen/choose 0 15)]
                        [u v {:capacity cap :cost cost}]))]
       (gen/let [num-edges (gen/choose 0 (* 2 n))
                 edges     (gen/vector edge-gen num-edges)
                 ;; Generate balanced demands by picking random supply->demand transfers
                 k-pairs   (gen/choose 1 4)
                 transfers (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                                  (gen/choose 0 (dec n))
                                                  (gen/choose 1 5))
                                       k-pairs)]
         (let [demands (reduce (fn [dm [u v amt]]
                                 (if (= u v)
                                   dm
                                   (-> dm
                                       (update u - amt)
                                       (update v + amt))))
                               (zipmap (range n) (repeat 0))
                               transfers)
               g0      (reduce-kv (fn [gr u d] (jaal/add-node gr u d))
                                  (jaal/directed)
                                  demands)]
           (jaal/add-edges g0 edges)))))))

(defn- valid-min-cost-flows?
  [g {:keys [cost flows]}]
  (let [nodes (jaal/nodes g)]
    (and
     ;; Capacity bounds and edge existence
     (every? (fn [[[u v] f]]
               (let [ed (jaal/edge-data g u v)]
                 (and (some? ed)
                      (pos? f)
                      (<= f (:capacity ed)))))
             flows)
     ;; Exact cost calculation
     (= cost (reduce-kv (fn [acc [u v] f]
                          (+ acc (* f (:cost (jaal/edge-data g u v)))))
                        0
                        flows))
     ;; Exact flow conservation: in-flow - out-flow == demand(u)
     (every? (fn [u]
               (let [d   (jaal/node-data g u)
                     out (reduce-kv (fn [s [a _] f] (if (= a u) (+ s f) s)) 0 flows)
                     in  (reduce-kv (fn [s [_ b] f] (if (= b u) (+ s f) s)) 0 flows)]
                 (= (- in out) d)))
             nodes))))

;; =============================================================================
;; Max-Flow & Max-Flow Min-Cut Properties
;; =============================================================================

(defspec max-flow-algorithms-agree-and-satisfy-min-cut-theorem 100
  (prop/for-all [[gr s t] gen-flow-network]
    (let [ek  (flow/edmonds-karp gr s t)
          din (flow/dinic gr s t)
          prl (flow/push-relabel gr s t)
          cut (flow/extract-min-cut din)]
      (and (= (:max-flow ek) (:max-flow din) (:max-flow prl))
           (>= (:max-flow din) 0)
           ;; Flow conservation for all 3 algorithms
           (valid-flow-conservation? gr ek)
           (valid-flow-conservation? gr din)
           (valid-flow-conservation? gr prl)
           ;; No augmenting path remains in residual graph
           (nil? (t/find-path (:residual-graph din) s t))
           ;; Max-Flow Min-Cut Theorem
           (= (:max-flow din) (:cut-value cut))
           (contains? (:source-side cut) s)
           (contains? (:sink-side cut) t)
           (= (set (jaal/nodes gr)) (into (:source-side cut) (:sink-side cut)))
           (empty? (filter (:sink-side cut) (:source-side cut)))
           (= (:max-flow din)
              (crossing-capacity gr (:source-side cut) (:sink-side cut)))))))

(defspec max-flow-zero-between-disconnected-components 50
  (prop/for-all [g1 (g/gen-graph-custom :directed 4 6)
                 g2 (g/gen-graph-custom :directed 4 6)]
    (let [combined (tx/disjoint-union g1 g2)]
      (= 0 (:max-flow (flow/dinic combined [0 0] [1 0]))))))

;; =============================================================================
;; Global Min-Cut & Gomory-Hu Tree Properties
;; =============================================================================

(defspec stoer-wagner-equals-minimum-over-all-st-min-cuts 80
  (prop/for-all [gr gen-small-undirected]
    (let [sw       (flow/stoer-wagner gr)
          nodes    (vec (jaal/nodes gr))
          all-cuts (for [i (range (count nodes))
                         j (range (inc i) (count nodes))]
                     (:cut-value (flow/s-t-min-cut gr (nth nodes i) (nth nodes j))))
          min-st   (reduce min all-cuts)]
      (and (= (:cut-value sw) min-st)
           (seq (:source-side sw))
           (seq (:sink-side sw))
           (= (set nodes) (into (:source-side sw) (:sink-side sw)))
           (= (:cut-value sw)
              (crossing-capacity gr (:source-side sw) (:sink-side sw)))))))

(defspec gomory-hu-tree-matches-all-pairs-st-min-cut 80
  (prop/for-all [gr gen-small-undirected]
    (let [tree  (flow/gomory-hu-tree gr)
          nodes (vec (jaal/nodes gr))]
      (and (= (dec (count nodes)) (jaal/edge-count tree))
           (every? true?
                   (for [i (range (count nodes))
                         j (range (inc i) (count nodes))
                         :let [u (nth nodes i)
                               v (nth nodes j)]]
                     (= (:cut-value (flow/s-t-min-cut gr u v))
                        (flow/min-cut-query tree u v))))))))

(defspec karger-stein-produces-valid-cut-at-least-stoer-wagner 60
  (prop/for-all [gr   gen-small-undirected
                 seed (gen/choose 1 10000)]
    (let [sw (flow/stoer-wagner gr)
          ks (flow/karger-stein gr {:seed seed :trials 4})]
      (and (>= (:cut-value ks) (:cut-value sw))
           (seq (:source-side ks))
           (seq (:sink-side ks))
           (= (set (jaal/nodes gr)) (into (:source-side ks) (:sink-side ks)))
           (= (:cut-value ks)
              (crossing-capacity gr (:source-side ks) (:sink-side ks)))))))

;; =============================================================================
;; Min-Cost Flow: SSP vs Network Simplex
;; =============================================================================

(defspec ssp-and-network-simplex-agree-on-nonnegative-networks 80
  (prop/for-all [gr (gen-min-cost-network false)]
    (let [ssp (flow/successive-shortest-path gr)
          nsx (flow/network-simplex gr)]
      (if (nil? ssp)
        (nil? nsx)
        (and (some? nsx)
             (= (:cost ssp) (:cost nsx))
             (valid-min-cost-flows? gr ssp)
             (valid-min-cost-flows? gr nsx))))))

(defspec ssp-and-network-simplex-agree-on-signed-cost-dags 80
  (prop/for-all [gr (gen-min-cost-network true)]
    (let [ssp (flow/successive-shortest-path gr)
          nsx (flow/network-simplex gr)]
      (if (nil? ssp)
        (nil? nsx)
        (and (some? nsx)
             (= (:cost ssp) (:cost nsx))
             (valid-min-cost-flows? gr ssp)
             (valid-min-cost-flows? gr nsx))))))

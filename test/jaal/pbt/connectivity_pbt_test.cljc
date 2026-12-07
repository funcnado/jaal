(ns jaal.pbt.connectivity-pbt-test
  "Property-based tests for jaal.connectivity: SCCs, bridges, articulation
   points, k-core decomposition, and exact reachability counts."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]
            [jaal.traversal :as t]))

(def ^:private gen-small-undirected
  (gen/let [n  (gen/choose 0 10)
            e  (gen/choose 0 20)
            gr (g/gen-graph-custom :undirected n e)]
    gr))

(def ^:private gen-small-directed
  (gen/let [n  (gen/choose 0 10)
            e  (gen/choose 0 20)
            gr (g/gen-graph-custom :directed n e)]
    gr))

;; =============================================================================
;; SCC Properties (Tarjan vs Kosaraju & Mutual Reachability)
;; =============================================================================

(defspec tarjan-and-kosaraju-agree-and-partition-nodes 100
  (prop/for-all [gr gen-small-directed]
    (let [t-sccs (conn/tarjan gr)
          k-sccs (conn/kosaraju gr)
          t-sets (set (map set t-sccs))
          k-sets (set (map set k-sccs))
          flat   (mapcat seq t-sccs)]
      (and (= t-sets k-sets)
           (= (count flat) (jaal/order gr))
           (= (set flat) (set (jaal/nodes gr)))
           ;; Every pair within an SCC is mutually reachable
           (every? (fn [comp]
                     (every? true?
                             (for [u comp
                                   v comp]
                               (and (t/reachable? gr u v)
                                    (t/reachable? gr v u)))))
                   t-sccs)))))

;; =============================================================================
;; Bridges & Articulation Points (Exact Cut-Oracle Verification)
;; =============================================================================

(defspec bridges-match-exact-edge-removal-oracle 100
  (prop/for-all [gr gen-small-undirected]
    (let [base-comps (count (conn/connected-components gr))
          reported   (set (map (fn [[u v]] (hash-set u v)) (conn/bridges gr)))
          all-edges  (set (for [[u nbrs] (:out-edges gr)
                                [v _]    nbrs
                                :when    (not= u v)]
                            (hash-set u v)))
          oracle     (set (filter (fn [pair]
                                    (let [[u v] (vec pair)
                                          g'    (jaal/remove-edge gr u v)]
                                      (> (count (conn/connected-components g')) base-comps)))
                                  all-edges))]
      (= reported oracle))))

(defspec articulation-points-match-exact-node-removal-oracle 100
  (prop/for-all [gr gen-small-undirected]
    (let [base-comps (count (conn/connected-components gr))
          reported   (conn/articulation-points gr)
          oracle     (set (filter (fn [u]
                                    (let [g' (jaal/remove-node gr u)]
                                      (> (count (conn/connected-components g')) base-comps)))
                                  (jaal/nodes gr)))]
      (= reported oracle))))

;; =============================================================================
;; K-Core Properties
;; =============================================================================

(defspec k-core-degree-and-core-number-consistency 100
  (prop/for-all [gr gen-small-undirected
                 k  (gen/choose 1 5)]
    (let [sub    (conn/k-core gr k)
          cores  (conn/core-numbers gr)
          shells (conn/shell-decomposition gr)]
      (and
       ;; Every node in k-core has simple degree >= k within the k-core
       (every? (fn [u]
                 (let [nbrs (disj (set (jaal/neighbor-ids sub u)) u)]
                   (>= (count nbrs) k)))
               (jaal/nodes sub))
       ;; Each node with core number c is in c-core and NOT in (c+1)-core
       (every? (fn [[u c]]
                 (and (jaal/has-node? (conn/k-core gr c) u)
                      (not (jaal/has-node? (conn/k-core gr (inc c)) u))))
               cores)
       ;; Shells partition all nodes and max shell matches degeneracy
       (= (set (jaal/nodes gr)) (set (mapcat seq (vals shells))))
       (= (conn/degeneracy gr) (if (empty? cores) 0 (apply max (vals cores))))))))

(defspec complete-graph-k-core-property 50
  (prop/for-all [n (gen/choose 3 10)]
    (let [edges (for [u (range n)
                      v (range (inc u) n)]
                  [u v 1])
          kn    (jaal/from-edges :undirected edges)]
      (and (= n (jaal/order (conn/k-core kn (dec n))))
           (= 0 (jaal/order (conn/k-core kn n)))
           (= (dec n) (conn/degeneracy kn))))))

;; =============================================================================
;; Exact Reachability Properties
;; =============================================================================

(defspec reachability-counts-match-bfs-for-all-nodes 100
  (prop/for-all [gr gen-small-directed]
    (let [desc-counts (conn/reachability-counts gr :descendants)
          anc-counts  (conn/reachability-counts gr :ancestors)
          gt          (jaal/transpose gr)]
      (and (every? (fn [u]
                     (= (get desc-counts u) (dec (count (t/bfs gr u)))))
                   (jaal/nodes gr))
           (every? (fn [u]
                     (= (get anc-counts u) (dec (count (t/bfs gt u)))))
                   (jaal/nodes gr))))))

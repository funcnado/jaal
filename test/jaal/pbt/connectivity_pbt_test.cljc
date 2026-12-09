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
            [jaal.dag :as dag]
            [jaal.pbt.generators :as g]
            [jaal.property :as prop-alg]
            [jaal.transform :as tx]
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

;; =============================================================================
;; Condensation, Biconnected Components & Block-Cut Tree Properties
;; =============================================================================

(defspec condensation-is-acyclic-dag-matching-sccs-and-cross-edges 100
  (prop/for-all [gr gen-small-directed]
    (let [{:keys [dag node->scc sccs]} (conn/condensation gr)
          c-graph (dag/to-graph dag)]
      (and (dag/dag? dag)
           (prop-alg/acyclic? c-graph)
           (= (count sccs) (dag/order dag))
           (= (set (jaal/nodes gr)) (set (keys node->scc)))
           ;; Every cross-SCC edge in gr exists in the condensation DAG
           (every? (fn [[u nbrs]]
                     (let [su (get node->scc u)]
                       (every? (fn [v]
                                 (let [sv (get node->scc v)]
                                   (or (= su sv) (dag/has-edge? dag su sv))))
                               (keys nbrs))))
                   (:out-edges gr))
           ;; Every edge in the condensation DAG is witnessed by at least one edge in gr
           (every? (fn [[su nbrs]]
                     (let [u-nodes (:nodes (dag/node-data dag su))]
                       (every? (fn [sv]
                                 (let [v-set (set (:nodes (dag/node-data dag sv)))]
                                   (some (fn [u]
                                           (some #(contains? v-set %) (jaal/successor-ids gr u)))
                                         u-nodes)))
                               (keys nbrs))))
                   (:out-edges c-graph))))))

(defspec biconnected-components-partition-simple-edges-and-block-cut-tree-is-bipartite-forest 100
  (prop/for-all [gr gen-small-undirected]
    (let [blocks       (conn/biconnected-components gr)
          {:keys [tree cut-vertices]} (conn/block-cut-tree gr)
          simple-edges (set (for [[u nbrs] (:out-edges gr)
                                  [v _]    nbrs
                                  :when    (not= u v)]
                              (hash-set u v)))]
      (and
       ;; Cut vertices equal articulation points
       (= cut-vertices (conn/articulation-points gr))
       ;; Block-cut graph is an acyclic bipartite forest
       (prop-alg/forest? tree)
       (prop-alg/bipartite? tree)
       ;; Every simple edge lies in exactly one biconnected component
       (every? (fn [e]
                 (let [[u v] (vec e)]
                   (= 1 (count (filter #(and (contains? % u) (contains? % v)) blocks)))))
               simple-edges)
       ;; Each block's induced subgraph is connected and has no articulation points
       (every? (fn [b]
                 (let [sub (tx/subgraph gr b)]
                   (and (>= (count b) 2)
                        (conn/connected? sub)
                        (empty? (conn/articulation-points sub)))))
               blocks)))))

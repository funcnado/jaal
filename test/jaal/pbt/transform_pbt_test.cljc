(ns jaal.pbt.transform-pbt-test
  "Property-based tests for jaal.transform covering functor laws, set algebra,
   contraction, closure/reduction, products, line graphs, power, and isomorphism."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]
            [jaal.transform :as tx]
            [jaal.traversal :as t]))

(def ^:private gen-same-kind-pair
  (gen/bind g/gen-graph-type
            (fn [kind]
              (gen/tuple (gen/let [n (gen/choose 0 8)
                                   e (gen/choose 0 15)
                                   gr (g/gen-graph-custom kind n e)]
                           gr)
                         (gen/let [n (gen/choose 0 8)
                                   e (gen/choose 0 15)
                                   gr (g/gen-graph-custom kind n e)]
                           gr)))))

(def ^:private gen-small-graph
  (gen/let [kind (gen/elements [:directed :undirected])
            n    (gen/choose 0 6)
            e    (gen/choose 0 12)
            gr   (g/gen-graph-custom kind n e)]
    gr))

(defn- dual-adjacency-valid?
  [graph]
  (let [from-out (for [[u nbrs] (:out-edges graph)
                       [v w]    nbrs]
                   [u v w])
        from-in  (for [[v nbrs] (:in-edges graph)
                       [u w]    nbrs]
                   [u v w])]
    (and (= (set from-out) (set from-in))
         (every? seq (vals (:out-edges graph)))
         (every? seq (vals (:in-edges graph))))))

;; =============================================================================
;; Functor & Filtering Properties
;; =============================================================================

(defspec map-nodes-functor-laws 100
  (prop/for-all [graph g/gen-graph]
    (let [f  #(vector :f %)
          h  #(vector :h %)
          m1 (-> graph (tx/map-nodes f) (tx/map-nodes h))
          m2 (tx/map-nodes graph (comp h f))]
      (and (= graph (tx/map-nodes graph identity))
           (= m1 m2)
           (= (jaal/order graph) (jaal/order m1))
           (= (jaal/edge-count graph) (jaal/edge-count m1))))))

(defspec map-edges-functor-laws 100
  (prop/for-all [graph g/gen-graph]
    (let [f  #(+ % 3)
          h  #(* % 2)
          m1 (-> graph (tx/map-edges f) (tx/map-edges h))
          m2 (tx/map-edges graph (comp h f))]
      (and (= graph (tx/map-edges graph identity))
           (= m1 m2)
           (dual-adjacency-valid? m1)))))

(defspec filter-nodes-and-edges-preserve-invariants 100
  (prop/for-all [graph g/gen-graph]
    (let [fn-all (tx/filter-nodes graph (constantly true))
          fn-ev  (tx/filter-nodes-indexed graph (fn [id _] (even? id)))
          fe-sub (tx/filter-edges graph (fn [_ _ w] (<= w 50)))
          kept   (set (jaal/nodes fn-ev))]
      (and (= graph fn-all)
           (dual-adjacency-valid? fn-ev)
           (dual-adjacency-valid? fe-sub)
           (every? even? kept)
           (every? #(contains? kept %) (keys (:out-edges fn-ev)))
           (= (jaal/order graph) (jaal/order fe-sub))
           (<= (jaal/edge-count fe-sub) (jaal/edge-count graph))))))

;; =============================================================================
;; Complement, Direction, Contraction & Closure/Reduction
;; =============================================================================

(defspec complement-involution-on-loopless-graphs 100
  (prop/for-all [graph g/gen-graph]
    (let [norm  (-> graph (tx/remove-self-loops) (tx/map-edges (constantly :w)))
          comp1 (tx/complement norm :w)
          comp2 (tx/complement comp1 :w)]
      (and (= (set (jaal/nodes norm)) (set (jaal/nodes comp1)))
           (dual-adjacency-valid? comp1)
           (= norm comp2)))))

(defspec direction-conversion-invariants 100
  (prop/for-all [graph g/gen-graph]
    (let [d (tx/to-directed graph)
          u (tx/to-undirected graph (fn [a _] a))]
      (and (jaal/directed? d)
           (jaal/undirected? u)
           (= (jaal/order graph) (jaal/order d) (jaal/order u))
           (dual-adjacency-valid? d)
           (dual-adjacency-valid? u)))))

(defspec contract-reduces-order-and-keeps-adjacency-consistent 100
  (prop/for-all [graph (gen/such-that #(>= (jaal/order %) 2) g/gen-graph)]
    (let [[a b]      (take 2 (jaal/nodes graph))
          contracted (tx/contract graph a b +)]
      (and (= (dec (jaal/order graph)) (jaal/order contracted))
           (jaal/has-node? contracted a)
           (not (jaal/has-node? contracted b))
           (not (jaal/has-edge? contracted a a))
           (dual-adjacency-valid? contracted)))))

(defspec transitive-closure-and-reduction-dag-laws 100
  (prop/for-all [dag g/gen-dag]
    (let [closed         (tx/transitive-closure dag)
          reduced        (tx/transitive-reduction dag)
          closed-of-red  (tx/transitive-closure reduced)
          red-of-closed  (tx/transitive-reduction closed)
          ;; Compare unweighted edge topologies
          edge-pairs     (fn [gr] (set (for [[u nbrs] (:out-edges gr)
                                             [v _]    nbrs]
                                         [u v])))]
      (and (some? reduced)
           (some? red-of-closed)
           ;; closure(reduction(G)) == closure(G)
           (= (edge-pairs closed) (edge-pairs closed-of-red))
           ;; reduction(closure(G)) == reduction(G)
           (= (edge-pairs reduced) (edge-pairs red-of-closed))
           ;; closure(closure(G)) == closure(G)
           (= (edge-pairs closed) (edge-pairs (tx/transitive-closure closed)))))))

;; =============================================================================
;; Set Algebra Properties
;; =============================================================================

(defspec set-algebra-laws 100
  (prop/for-all [[g1 g2] gen-same-kind-pair]
    (let [u   (tx/union g1 g2)
          i1  (tx/intersection g1 g1)
          d1  (tx/difference g1 g1)
          du  (tx/disjoint-union g1 g2)
          sd1 (tx/symmetric-difference g1 g2)
          sd2 (tx/symmetric-difference g2 g1)]
      (and (= g1 (tx/union g1 g1))
           (= g1 i1)
           (= 0 (jaal/order d1))
           (= 0 (jaal/edge-count d1))
           (= (into (set (jaal/nodes g1)) (jaal/nodes g2))
              (set (jaal/nodes u)))
           (= (+ (jaal/order g1) (jaal/order g2)) (jaal/order du))
           (= (+ (jaal/edge-count g1) (jaal/edge-count g2)) (jaal/edge-count du))
           (= (jaal/order sd1) (jaal/order sd2))
           (= (jaal/edge-count sd1) (jaal/edge-count sd2))
           ;; Every edge in symmetric-difference belongs to strictly one input
           (every? (fn [[a b]]
                     (not= (jaal/has-edge? g1 a b) (jaal/has-edge? g2 a b)))
                   (for [[a nbrs] (:out-edges sd1)
                         [b _]    nbrs]
                     [a b]))))))

;; =============================================================================
;; Products, Line Graph, Power & Structural Comparison
;; =============================================================================

(defspec graph-products-order-and-edge-invariants 100
  (prop/for-all [[raw1 raw2] gen-same-kind-pair]
    (let [g1   (tx/remove-self-loops raw1)
          g2   (tx/remove-self-loops raw2)
          v1   (jaal/order g1)
          v2   (jaal/order g2)
          e1   (jaal/edge-count g1)
          e2   (jaal/edge-count g2)
          cart (tx/cartesian-product g1 g2)
          tens (tx/tensor-product g1 g2)
          strg (tx/strong-product g1 g2)
          lex  (tx/lexicographic-product g1 g2)]
      (and (= (* v1 v2) (jaal/order cart) (jaal/order tens) (jaal/order strg) (jaal/order lex))
           (= (+ (* v1 e2) (* v2 e1)) (jaal/edge-count cart))
           (= (if (jaal/directed? g1) (* e1 e2) (* 2 e1 e2)) (jaal/edge-count tens))
           (= (+ (jaal/edge-count cart) (jaal/edge-count tens)) (jaal/edge-count strg))
           (= (+ (* v1 e2) (* e1 v2 v2)) (jaal/edge-count lex))))))

(defspec line-graph-order-and-edge-count-invariants 100
  (prop/for-all [raw g/gen-graph]
    (let [graph (tx/remove-self-loops raw)
          lg    (tx/line-graph graph)
          expected-edges
          (if (jaal/directed? graph)
            (reduce + 0 (map #(* (jaal/in-degree graph %) (jaal/out-degree graph %))
                             (jaal/nodes graph)))
            (reduce + 0 (map #(let [d (jaal/out-degree graph %)]
                                (quot (* d (dec d)) 2))
                             (jaal/nodes graph))))]
      (and (= (jaal/edge-count graph) (jaal/order lg))
           (= expected-edges (jaal/edge-count lg))
           (dual-adjacency-valid? lg)))))

(defspec power-matches-exact-bfs-distance-bound 100
  (prop/for-all [graph gen-small-graph
                 k     (gen/choose 1 4)]
    (let [pk (tx/power graph k)]
      (and (= graph (tx/power graph 1))
           (= (set (jaal/nodes graph)) (set (jaal/nodes pk)))
           ;; Every non-loop pair (u, v) has an edge in G^k iff shortest path <= k
           (every? true?
                   (for [u     (jaal/nodes graph)
                         v     (jaal/nodes graph)
                         :when (not= u v)]
                     (let [p (t/find-path graph u v)]
                       (= (jaal/has-edge? pk u v)
                          (boolean (and p (<= (dec (count p)) k)))))))))))

(defspec subgraph-and-isomorphism-properties 100
  (prop/for-all [graph gen-small-graph]
    (let [ids       (vec (jaal/nodes graph))
          sub       (if (seq ids)
                      (tx/subgraph graph (take (max 1 (quot (count ids) 2)) ids))
                      graph)
          reindexed (tx/disjoint-union (jaal/new-graph (:kind graph)) graph)]
      (and (tx/subgraph? graph graph)
           (tx/subgraph? sub graph)
           (tx/isomorphic? graph graph)
           (tx/isomorphic? graph reindexed)
           (tx/isomorphic? graph (tx/normalize-node-ids graph))))))

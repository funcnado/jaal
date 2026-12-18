(ns jaal.pbt.analytics-pbt-test
  "Property-based tests for jaal.centrality, jaal.health, and jaal.approximate."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop-check]
               :cljs [clojure.test.check.properties :as prop-check :include-macros true])
            [jaal.approximate :as approx]
            [jaal.centrality :as cent]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.health :as health]
            [jaal.pathfinding :as pf]
            [jaal.pbt.generators :as g]
            [jaal.property :as prop]
            [jaal.transform :as tx]))

(defn- close?
  [a b eps]
  (< (abs (- (double a) (double b))) eps))

(defn- valid-vertex-cover?
  [g cover]
  (every? (fn [[u nbrs]]
            (every? (fn [v] (or (contains? cover u) (contains? cover v)))
                    (keys nbrs)))
          (:out-edges g)))

(defn- brute-force-min-vertex-cover
  "Exact minimum vertex cover size on small undirected graphs (<= 9 nodes)."
  [g]
  (let [edges (vec (for [[u nbrs] (:out-edges g)
                         v        (keys nbrs)
                         :when    (<= (compare u v) 0)]
                     [u v]))
        m     (count edges)]
    (letfn [(dfs [idx cover]
              (if (>= idx m)
                (count cover)
                (let [[u v] (nth edges idx)]
                  (if (or (contains? cover u) (contains? cover v))
                    (dfs (inc idx) cover)
                    (min (dfs (inc idx) (conj cover u))
                         (dfs (inc idx) (conj cover v)))))))]
      (dfs 0 #{}))))

;; =============================================================================
;; Centrality Invariants
;; =============================================================================

(defspec pagerank-harmonic-betweenness-and-full-sample-approx-invariants 60
  (prop-check/for-all [gr (gen/let [kind g/gen-graph-type
                                    n    (gen/choose 1 8)
                                    e    (gen/choose 0 18)]
                            (g/gen-graph-custom kind n e (gen/choose 1 10)))]
    (let [n    (jaal/order gr)
          pr   (cent/pagerank gr)
          hm   (cent/harmonic gr)
          bt   (cent/betweenness gr)
          ap-b (approx/betweenness gr {:samples n :seed 1})
          ap-h (approx/harmonic gr {:samples n :seed 1})
          ap-c (approx/closeness gr {:samples n :seed 1})
          ex-c (cent/closeness gr)]
      (and
       ;; PageRank is a valid probability distribution summing to 1.0
       (every? #(>= % 0.0) (vals pr))
       (close? 1.0 (reduce + 0.0 (vals pr)) 1e-4)
       ;; Harmonic in [0, 1] and betweenness >= 0
       (every? #(and (>= % 0.0) (<= % 1.000001)) (vals hm))
       (every? #(>= % 0.0) (vals bt))
       ;; Full-sample approximations equal exact centrality
       (every? #(close? (get bt %) (get ap-b %) 1e-6) (jaal/nodes gr))
       (every? #(close? (get hm %) (get ap-h %) 1e-6) (jaal/nodes gr))
       (every? #(close? (get ex-c %) (get ap-c %) 1e-6) (jaal/nodes gr))))))

(defspec personalized-pagerank-distribution-uniform-and-csr-parity 60
  (prop-check/for-all [[gr pers]
                       (gen/let [kind g/gen-graph-type
                                 n    (gen/choose 1 8)
                                 e    (gen/choose 0 18)
                                 gr   (g/gen-graph-custom kind n e (gen/choose 1 10))
                                 ws   (gen/vector (gen/choose 0 10) n)
                                 pos  (gen/choose 0 (dec n))]
                         (let [ns  (vec (jaal/nodes gr))
                               ws' (update ws pos #(max 1 %))]
                           [gr (zipmap ns ws')]))]
    (let [nodes (jaal/nodes gr)
          unif  (zipmap nodes (repeat 1.0))
          pr0   (cent/pagerank gr)
          pr-u  (cent/pagerank gr {:personalization unif})
          ppr   (cent/personalized-pagerank gr pers)
          ppr-c (cent/personalized-pagerank (csr/from-graph gr) pers)]
      (and (every? #(>= % 0.0) (vals ppr))
           (close? 1.0 (reduce + 0.0 (vals ppr)) 1e-4)
           (every? #(close? (get pr0 %) (get pr-u %) 1e-4) nodes)
           (every? #(close? (get ppr %) (get ppr-c %) 1e-6) nodes)))))

;; =============================================================================
;; Health Metrics Invariants
;; =============================================================================

(defspec health-radius-diameter-efficiency-and-assortativity-laws 60
  (prop-check/for-all [gr (gen/let [n   (gen/choose 1 8)
                                    e   (gen/choose 0 18)
                                    raw (g/gen-graph-custom :undirected n e (gen/return 1))]
                            (tx/remove-self-loops raw))]
    (let [rad  (health/radius gr)
          diam (health/diameter gr)
          apl  (health/average-path-length gr)
          ge   (health/global-efficiency gr)
          ale  (health/average-local-efficiency gr)
          ass  (health/assortativity gr)]
      (and (>= ge 0.0) (<= ge 1.000001)
           (>= ale 0.0) (<= ale 1.000001)
           (>= ass -1.000001) (<= ass 1.000001)
           (if (prop/connected? gr)
             (and (some? rad)
                  (some? diam)
                  (<= rad diam)
                  ;; Undirected triangle inequality: diameter <= 2 * radius
                  (<= diam (* 2 rad))
                  (every? (fn [u]
                            (let [ec (health/eccentricity gr u)]
                              (and (<= rad ec) (<= ec diam))))
                          (jaal/nodes gr))
                  (if (> (jaal/order gr) 1)
                    (and (some? apl) (<= 1.0 apl) (<= apl diam))
                    (nil? apl)))
             (and (nil? rad) (nil? diam) (nil? apl)))))))

(defspec health-center-periphery-and-pseudo-periphery-laws 60
  (prop-check/for-all [gr (gen/let [n   (gen/choose 1 8)
                                    e   (gen/choose 0 18)
                                    raw (g/gen-graph-custom :undirected n e (gen/choose 1 5))]
                            (tx/remove-self-loops raw))]
    (let [eccs (health/eccentricities gr)
          ctr  (health/center gr)
          per  (health/periphery gr)
          pper (health/pseudo-periphery gr)]
      (if (prop/connected? gr)
        (let [rad  (health/radius gr)
              diam (health/diameter gr)]
          (and (= (set (keys eccs)) (set (jaal/nodes gr)))
               (seq ctr)
               (seq per)
               (every? #(= (get eccs %) rad) ctr)
               (every? #(= (get eccs %) diam) per)
               ;; Every peripheral vertex is pseudo-peripheral in undirected graphs
               (every? #(contains? pper %) per)
               ;; Every pseudo-peripheral vertex satisfies the definition
               (every? (fn [v]
                         (let [dists (pf/single-source-distances gr v)
                               ev    (get eccs v)]
                           (every? (fn [[u d]]
                                     (or (not= d ev) (= (get eccs u) ev)))
                                   dists)))
                       pper)))
        (and (nil? eccs) (nil? ctr) (nil? per) (nil? pper))))))

;; =============================================================================
;; Approximation Guarantees
;; =============================================================================

(defspec approx-diameter-lower-bound-and-exact-on-trees 60
  (prop-check/for-all [tr   g/gen-tree
                       seed (gen/choose 1 10000)]
    ;; Double-BFS sweep is mathematically EXACT on all trees!
    (= (health/diameter tr)
       (approx/diameter tr {:sweeps 1 :seed seed}))))

(defspec approx-diameter-never-exceeds-exact-diameter 60
  (prop-check/for-all [gr   (gen/let [n (gen/choose 1 8)
                                      e (gen/choose 0 18)]
                              (g/gen-graph-custom :undirected n e (gen/choose 1 10)))
                       seed (gen/choose 1 10000)]
    (let [ex (health/diameter gr)
          ap (approx/diameter gr {:sweeps 2 :seed seed})]
      (if (nil? ex)
        (nil? ap)
        (and (some? ap) (<= ap ex))))))

(defspec approx-vertex-cover-is-valid-and-within-2x-optimal 80
  (prop-check/for-all [gr (gen/let [n (gen/choose 0 8)
                                    e (gen/choose 0 16)]
                            (g/gen-graph-custom :undirected n e (gen/return 1)))]
    (let [cover (approx/vertex-cover gr)
          opt   (brute-force-min-vertex-cover gr)]
      (and (valid-vertex-cover? gr cover)
           (>= (count cover) opt)
           (<= (count cover) (* 2 opt))))))

(defspec approx-max-clique-is-valid-clique-and-bounded-by-omega 60
  (prop-check/for-all [gr (gen/let [n   (gen/choose 0 9)
                                    e   (gen/choose 0 20)
                                    raw (g/gen-graph-custom :undirected n e (gen/return 1))]
                            (tx/remove-self-loops raw))]
    (let [approx-c (approx/max-clique gr)
          exact-c  (prop/max-clique gr)]
      (and (<= (count approx-c) (count exact-c))
           (every? (fn [u]
                     (every? (fn [v] (or (= u v) (jaal/has-edge? gr u v)))
                             approx-c))
                   approx-c)))))

(defn- combinations
  [xs k]
  (cond
    (zero? k) [[]]
    (empty? xs) []
    :else (concat (map #(conj % (first xs)) (combinations (rest xs) (dec k)))
                  (combinations (rest xs) k))))

(defn- brute-force-k-center-opt
  "Exact optimal k-center radius on small connected undirected graphs (<= 7 nodes)."
  [g k]
  (let [nodes (vec (jaal/nodes g))
        k'    (min k (count nodes))
        dists (into {} (map (fn [u] [u (pf/single-source-distances g u)]) nodes))]
    (reduce min
            (for [cs (combinations nodes k')]
              (reduce max
                      0
                      (for [u nodes]
                        (reduce min (map #(get-in dists [% u]) cs))))))))

(defspec approx-k-center-is-valid-and-within-2x-optimal 60
  (prop-check/for-all [[gr k seed]
                       (gen/let [n    (gen/choose 1 7)
                                 e    (gen/choose (dec n) 16)
                                 raw  (g/gen-graph-custom :undirected n e (gen/choose 1 10))
                                 k    (gen/choose 1 7)
                                 seed (gen/choose 1 10000)]
                         [(tx/remove-self-loops raw) k seed])]
    (let [res (approx/k-center gr k {:seed seed})]
      (if-not (prop/connected? gr)
        (nil? res)
        (let [{:keys [centers radius assignments]} res
              n     (jaal/order gr)
              c-set (set centers)
              opt   (brute-force-k-center-opt gr k)]
          (and (= (count centers) (min k n))
               (= (count c-set) (count centers))
               (= (set (keys assignments)) (set (jaal/nodes gr)))
               (every? #(contains? c-set %) (vals assignments))
               (every? #(= % (get assignments %)) centers)
               (>= radius opt)
               (<= radius (* 2 opt))))))))

(defspec approx-transitivity-in-unit-interval-and-zero-on-trees 50
  (prop-check/for-all [tr   g/gen-tree
                       seed (gen/choose 1 10000)]
    (= 0.0 (approx/transitivity tr {:samples 100 :seed seed}))))

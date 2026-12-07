(ns jaal.pbt.generator-pbt-test
  "Property-based tests for jaal.generator.{classic,random,maze} and jaal.grid."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop-check]
               :cljs [clojure.test.check.properties :as prop-check :include-macros true])
            [jaal.core :as jaal]
            [jaal.generator.classic :as classic]
            [jaal.generator.maze :as maze]
            [jaal.generator.random :as random]
            [jaal.grid :as grid]
            [jaal.property :as prop]))

(def ^:private all-maze-algos
  [maze/binary-tree
   maze/sidewinder
   maze/recursive-backtracker
   maze/hunt-and-kill
   maze/aldous-broder
   maze/wilson
   maze/kruskal
   maze/prim-simplified
   maze/prim-true
   maze/ellers
   maze/growing-tree
   maze/recursive-division])

(defn- valid-grid-maze?
  [{:keys [graph rows cols]}]
  (let [n (* rows cols)]
    (and (= n (jaal/order graph))
         (= (dec n) (jaal/edge-count graph))
         (prop/tree? graph)
         ;; Every passage connects Manhattan-distance-1 adjacent grid cells
         (every? (fn [[u nbrs]]
                   (every? (fn [v] (= 1 (grid/manhattan-distance u v cols)))
                           (keys nbrs)))
                 (:out-edges graph)))))

(defspec all-12-maze-algorithms-always-produce-grid-spanning-trees 40
  (prop-check/for-all [rows (gen/choose 1 7)
                       cols (gen/choose 1 7)
                       seed (gen/choose 1 100000)]
    (every? (fn [f] (valid-grid-maze? (f rows cols {:seed seed})))
            all-maze-algos)))

(defspec random-tree-always-produces-valid-tree 80
  (prop-check/for-all [n    (gen/choose 1 15)
                       seed (gen/choose 1 100000)]
    (let [t (random/random-tree n {:seed seed})]
      (and (= n (jaal/order t))
           (prop/tree? t)))))

(defspec random-regular-produces-exact-d-regular-simple-graph 60
  (prop-check/for-all [half-n (gen/choose 2 7)
                       d      (gen/choose 0 3)
                       seed   (gen/choose 1 100000)]
    (let [n (* 2 half-n)
          g (random/random-regular n d {:seed seed})]
      (and (some? g)
           (= n (jaal/order g))
           (prop/regular? g d)))))

(defspec randomize-degree-sequence-preserves-exact-degrees 60
  (prop-check/for-all [n    (gen/choose 4 12)
                       seed (gen/choose 1 100000)]
    (let [g     (random/erdos-renyi-gnp n 0.45 {:seed seed})
          g'    (random/randomize-degree-sequence g {:seed (inc seed)})
          nodes (jaal/nodes g)]
      (and (= (jaal/order g) (jaal/order g'))
           (= (jaal/edge-count g) (jaal/edge-count g'))
           (every? #(= (jaal/out-degree g %) (jaal/out-degree g' %)) nodes)))))

(defspec erdos-renyi-gnm-and-gnp-boundary-invariants 60
  (prop-check/for-all [n    (gen/choose 1 10)
                       m    (gen/choose 0 60)
                       seed (gen/choose 1 100000)]
    (let [max-e (quot (* n (dec n)) 2)
          gnm   (random/erdos-renyi-gnm n m {:seed seed})
          g0    (random/erdos-renyi-gnp n 0.0 {:seed seed})
          g1    (random/erdos-renyi-gnp n 1.0 {:seed seed})]
      (and (= (min m max-e) (jaal/edge-count gnm))
           (= 0 (jaal/edge-count g0))
           (prop/complete? g1)))))

(defspec classic-families-structural-laws 50
  (prop-check/for-all [n (gen/choose 3 10)
                       d (gen/choose 0 4)]
    (let [kn  (classic/complete n)
          cn  (classic/cycle-graph n)
          qd  (classic/hypercube d)
          kmn (classic/complete-bipartite n (inc d))]
      (and (prop/complete? kn)
           (prop/regular? cn 2)
           (prop/connected? cn)
           (prop/regular? qd d)
           (prop/bipartite? qd)
           (prop/bipartite? kmn)
           (= (* n (inc d)) (jaal/edge-count kmn))))))

(defspec toroidal-distances-bounded-by-euclidean-grid-distances 80
  (prop-check/for-all [rows (gen/choose 2 12)
                       cols (gen/choose 2 12)
                       r1   (gen/choose 0 11)
                       c1   (gen/choose 0 11)
                       r2   (gen/choose 0 11)
                       c2   (gen/choose 0 11)]
    (let [u (grid/coord->id (mod r1 rows) (mod c1 cols) cols)
          v (grid/coord->id (mod r2 rows) (mod c2 cols) cols)]
      (and (<= (grid/toroidal-manhattan-distance u v rows cols)
               (grid/manhattan-distance u v cols))
           (<= (grid/toroidal-chebyshev-distance u v rows cols)
               (grid/chebyshev-distance u v cols))
           (<= (grid/toroidal-octile-distance u v rows cols)
               (+ (grid/octile-distance u v cols) 1e-9))))))

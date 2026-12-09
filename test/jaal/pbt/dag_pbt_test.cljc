(ns jaal.pbt.dag-pbt-test
  "Property-based tests for jaal.dag: acyclicity enforcement, topological
   generations, shortest/longest paths vs Bellman-Ford, ancestors/descendants/LCA,
   and exact path counts."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.set :as set]
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.dag :as dag]
            [jaal.pathfinding :as pf]
            [jaal.pathfinding.impl.bellman-ford :as bf]
            [jaal.pbt.generators :as g]
            [jaal.property.cyclicity :as cyc]
            [jaal.transform :as tx]))

(defn- gen-weighted-dag
  [max-n weight-gen]
  (gen/bind
   (gen/choose 1 max-n)
   (fn [n]
     (if (< n 2)
       (gen/return (dag/add-node (dag/new-dag) 0))
       (let [max-e    (min 24 (quot (* n (dec n)) 2))
             edge-gen (gen/let [u (gen/choose 0 (- n 2))
                                v (gen/choose (inc u) (dec n))
                                w weight-gen]
                        [u v w])]
         (gen/let [ne (gen/choose 0 max-e)
                   es (gen/vector edge-gen ne)]
           (let [d0 (reduce dag/add-node (dag/new-dag) (range n))]
             (dag/add-edges! d0 es))))))))

(defn- brute-force-path-count
  [g from to]
  (if (= from to)
    1
    (reduce + 0 (map #(brute-force-path-count g % to) (jaal/successor-ids g from)))))

(defspec dag-enforces-acyclicity-on-random-edge-insertions 100
  (prop/for-all [n     (gen/choose 2 8)
                 edges (gen/vector (g/gen-edge-triple 8 (gen/choose 1 10)) 0 20)]
    (let [d0 (reduce dag/add-node (dag/new-dag) (range n))]
      (every? true?
              (second
               (reduce (fn [[cur-d checks] [u v w]]
                         (let [u     (mod u n)
                               v     (mod v n)
                               nxt   (dag/add-edge cur-d u v w)
                               raw   (jaal/add-edge (dag/to-graph cur-d) u v w)
                               ac?   (cyc/acyclic? raw)]
                           (if ac?
                             [nxt (conj checks (and (some? nxt) (cyc/acyclic? (dag/to-graph nxt))))]
                             [cur-d (conj checks (nil? nxt))])))
                       [d0 []]
                       edges))))))

(defspec dag-topological-sort-and-generations-respect-all-edges 100
  (prop/for-all [d (gen-weighted-dag 10 (gen/choose 1 20))]
    (let [g    (dag/to-graph d)
          ts   (dag/topological-sort d)
          pos  (zipmap ts (range))
          gens (dag/topological-generations d)
          gmap (into {} (for [[gi layer] (map-indexed vector gens)
                              u          layer]
                          [u gi]))]
      (and (= (set (dag/nodes d)) (set ts) (set (keys gmap)))
           (= (dag/order d) (count ts) (reduce + 0 (map count gens)))
           (every? (fn [[u nbrs]]
                     (every? (fn [v]
                               (and (< (get pos u) (get pos v))
                                    (< (get gmap u) (get gmap v))))
                             (keys nbrs)))
                   (:out-edges g))))))

(defspec dag-shortest-path-matches-bellman-ford-with-negative-weights 80
  (prop/for-all [d (gen-weighted-dag 8 (gen/choose -15 20))]
    (let [g     (dag/to-graph d)
          n     (dag/order d)
          src   0
          dst   (dec n)
          dists (dag/single-source-distances d src)
          sp    (dag/shortest-path d src dst)
          bf-sp (bf/shortest-path g src dst)]
      (if (nil? bf-sp)
        (and (nil? sp) (not (contains? dists dst)))
        (and (some? sp)
             (= (:weight sp) (:weight bf-sp) (get dists dst))
             (= src (first (:nodes sp)))
             (= dst (peek (:nodes sp))))))))

(defspec dag-longest-path-matches-negated-shortest-path 80
  (prop/for-all [d (gen-weighted-dag 8 (gen/choose -10 20))]
    (let [g     (dag/to-graph d)
          neg-d (dag/from-graph! (tx/map-edges g -))
          n     (dag/order d)
          src   0
          dst   (dec n)
          lp    (dag/longest-path d src dst)
          nsp   (dag/shortest-path neg-d src dst)
          glp   (dag/longest-path d)]
      (if (nil? lp)
        (nil? nsp)
        (and (some? nsp)
             (= (:weight lp) (- (:weight nsp)))
             (<= (:weight lp) (:weight glp)))))))

(defspec dag-ancestors-descendants-and-lca-invariants 80
  (prop/for-all [d (gen-weighted-dag 8 (gen/return 1))]
    (let [nodes (vec (dag/nodes d))
          a     (first nodes)
          b     (peek nodes)
          anc-a (dag/ancestors d a)
          anc-b (dag/ancestors d b)
          comm  (set/intersection anc-a anc-b)
          lcas  (dag/lowest-common-ancestors d a b)]
      (and
       ;; Symmetry: u in ancestors(v) <=> v in descendants(u)
       (every? (fn [u]
                 (every? (fn [v]
                           (= (contains? (dag/ancestors d v) u)
                              (contains? (dag/descendants d u) v)))
                         nodes))
               nodes)
       ;; Every LCA is a common ancestor and has no other common ancestor as proper descendant
       (set/subset? lcas comm)
       (every? (fn [l]
                 (not-any? (fn [c] (and (not= c l) (contains? (dag/descendants d l) c)))
                           comm))
               lcas)
       ;; Every common ancestor reaches at least one LCA
       (every? (fn [c]
                 (some #(contains? (dag/descendants d c) %) lcas))
               comm)))))

(defspec dag-path-count-matches-brute-force-enumeration 80
  (prop/for-all [d (gen-weighted-dag 7 (gen/return 1))]
    (let [g (dag/to-graph d)
          n (dag/order d)]
      (every? true?
              (for [u (range n)
                    v (range n)]
                (= (dag/path-count d u v)
                   (brute-force-path-count g u v)))))))

(defspec dag-semiring-paths-agree-with-dijkstra-and-transitive-ops-preserve-reachability 80
  (prop/for-all [d (gen-weighted-dag 7 (gen/choose 1 15))]
    (let [g     (dag/to-graph d)
          n     (dag/order d)
          src   0
          dst   (dec n)
          mg    (tx/map-edges g (fn [w] {:w w :hops 1}))
          md    (dag/from-graph! mg)
          opts  {:zero    {:w 0 :hops 0}
                 :add     (fn [a b] {:w (+ (:w a) (:w b)) :hops (+ (:hops a) (:hops b))})
                 :compare (fn [a b] (compare [(:w a) (:hops a)] [(:w b) (:hops b)]))}
          d-sp  (dag/shortest-path md src dst opts)
          g-sp  (pf/dijkstra mg src dst opts)
          tr    (dag/transitive-reduction d)
          tc    (dag/transitive-closure d)]
      (and (= (:weight d-sp) (:weight g-sp))
           (dag/dag? tr)
           (dag/dag? tc)
           (<= (dag/edge-count tr) (dag/edge-count d) (dag/edge-count tc))
           (every? (fn [u]
                     (= (dag/descendants d u)
                        (dag/descendants tr u)
                        (dag/descendants tc u)))
                   (dag/nodes d))))))

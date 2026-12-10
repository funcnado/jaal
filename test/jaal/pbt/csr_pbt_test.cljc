(ns jaal.pbt.csr-pbt-test
  "Property-based tests for jaal.csr: lossless Graph <-> CSRGraph roundtrips,
   from-edges last-edge-wins parity, transpose involution, common-neighbor
   intersections, and exact algorithm parity across traversal, pathfinding,
   and centrality."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.set :as set]
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.centrality :as cent]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.pathfinding :as pf]
            [jaal.pbt.generators :as g]
            [jaal.traversal :as trav]))

(defn- maps-approx=
  [m1 m2 eps]
  (and (= (set (keys m1)) (set (keys m2)))
       (every? (fn [k] (<= (abs (- (double (get m1 k)) (double (get m2 k)))) eps))
               (keys m1))))

(defn- graphs-equiv?
  "Checks structural and numeric weight equality between two `Graph`s (allowing
   integer vs double weight comparison via `==`)."
  [g1 g2]
  (and (= (:kind g1) (:kind g2))
       (= (set (jaal/nodes g1)) (set (jaal/nodes g2)))
       (= (jaal/edge-count g1) (jaal/edge-count g2))
       (every? (fn [u]
                 (let [s1 (jaal/successors g1 u)
                       s2 (jaal/successors g2 u)]
                   (and (= (set (keys s1)) (set (keys s2)))
                        (every? (fn [v] (== (get s1 v) (get s2 v))) (keys s1)))))
               (jaal/nodes g1))))

(defspec csr-roundtrip-preserves-topology-and-weights 100
  (prop/for-all [kind (gen/elements [:directed :undirected])
                 n    (gen/choose 0 12)
                 es   (gen/vector (g/gen-edge-triple 12 (gen/choose 1 20)) 0 35)]
    (let [g0 (reduce jaal/add-node (jaal/new-graph kind) (range n))
          g1 (reduce (fn [acc [u v w]]
                       (if (pos? n)
                         (jaal/add-edge acc (mod u n) (mod v n) w)
                         acc))
                     g0
                     es)
          c  (csr/from-graph g1)
          g2 (csr/to-graph c)]
      (and (= (jaal/order g1) (csr/order c))
           (= (jaal/edge-count g1) (csr/edge-count c))
           (graphs-equiv? g1 g2)))))

(defspec csr-from-edges-matches-graph-from-edges-with-duplicates 100
  (prop/for-all [kind (gen/elements [:directed :undirected])
                 n    (gen/choose 1 12)
                 raw  (gen/vector (g/gen-edge-triple 12 (gen/choose 1 50)) 0 45)]
    (let [es  (mapv (fn [[u v w]] [(mod u n) (mod v n) w]) raw)
          g0  (reduce jaal/add-node (jaal/new-graph kind) (range n))
          g1  (jaal/add-edges g0 es)
          c1  (csr/from-edges kind n es)
          c2  (csr/from-graph g1)]
      (and (csr/equiv? c1 c2)
           (graphs-equiv? g1 (csr/to-graph c1))))))

(defspec csr-transpose-matches-graph-transpose-and-is-involution 100
  (prop/for-all [g g/gen-directed-graph]
    (let [c  (csr/from-graph g)
          ct (csr/transpose c)]
      (and (graphs-equiv? (jaal/transpose g) (csr/to-graph ct))
           (csr/equiv? c (csr/transpose ct))))))

(defspec csr-common-neighbors-matches-set-intersection 100
  (prop/for-all [g g/gen-undirected-graph]
    (let [c  (csr/from-graph g)
          ns (vec (jaal/nodes g))]
      (every? (fn [u]
                (every? (fn [v]
                          (let [expected (set/intersection
                                          (set (jaal/successor-ids g u))
                                          (set (jaal/successor-ids g v)))
                                actual   (set (csr/common-neighbors c u v))]
                            (and (= expected actual)
                                 (= (count expected) (csr/common-neighbor-count c u v)))))
                        ns))
              ns))))

(defspec csr-traversal-matches-graph-traversal 100
  (prop/for-all [g g/gen-graph]
    (let [c  (csr/from-graph g)
          ns (vec (jaal/nodes g))]
      (if (empty? ns)
        true
        (let [s (first ns)
              t (last ns)]
          (and (= (set (trav/bfs g s)) (set (trav/bfs c s)))
               (= (set (trav/dfs g s)) (set (trav/dfs c s)))
               (= (trav/reachable? g s t) (trav/reachable? c s t))
               (= (count (trav/find-path g s t)) (count (trav/find-path c s t)))
               (if (jaal/directed? g)
                 (let [tg (trav/topological-sort g)
                       tc (trav/topological-sort c)]
                   (if (nil? tg)
                     (nil? tc)
                     (and (= (count tg) (count tc))
                          (let [pos (zipmap tc (range))]
                            (every? (fn [u]
                                      (every? (fn [v] (< (pos u) (pos v)))
                                              (csr/successor-ids c u)))
                                    tc)))))
                 true)))))))

(defspec csr-dijkstra-matches-graph-dijkstra 100
  (prop/for-all [g g/gen-graph]
    (let [c  (csr/from-graph g)
          ns (vec (jaal/nodes g))]
      (if (empty? ns)
        true
        (let [s   (first ns)
              t   (last ns)
              dg  (pf/single-source-distances g s)
              dc  (pf/single-source-distances c s)
              pg  (pf/dijkstra g s t)
              pc  (pf/dijkstra c s t)]
          (and (maps-approx= dg dc 1e-9)
               (if (nil? pg)
                 (nil? pc)
                 (and (some? pc)
                      (<= (abs (- (double (:weight pg)) (double (:weight pc)))) 1e-9)
                      (= s (first (:nodes pc)))
                      (= t (last (:nodes pc)))))))))))

(defspec csr-centrality-matches-graph-centrality 50
  (prop/for-all [g g/gen-graph]
    (let [c (csr/from-graph g)]
      (and (maps-approx= (cent/degree g) (cent/degree c) 1e-9)
           (maps-approx= (cent/pagerank g) (cent/pagerank c) 1e-6)
           (maps-approx= (cent/eigenvector g) (cent/eigenvector c) 1e-6)
           (maps-approx= (cent/alpha g) (cent/alpha c) 1e-6)
           (maps-approx= (cent/katz g) (cent/katz c) 1e-6)
           (let [hg (cent/hits g)
                 hc (cent/hits c)]
             (and (maps-approx= (:hubs hg) (:hubs hc) 1e-6)
                  (maps-approx= (:authorities hg) (:authorities hc) 1e-6)))))))

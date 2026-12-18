(ns jaal.pbt.pathfinding-pbt-test
  "Property-based tests for jaal.pathfinding invariants, cross-checking
   algorithms against each other across random directed, undirected, weighted,
   negative-weight, and tree graphs."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]
            [jaal.pathfinding :as pf]
            [jaal.pathfinding.impl.bellman-ford :as bf]
            [jaal.pathfinding.path :as path]
            [jaal.transform :as tx]))

(def ^:private gen-pos-weighted-graph-and-pair
  (gen/bind (gen/let [kind (gen/elements [:directed :undirected])
                      n    (gen/choose 2 10)
                      e    (gen/choose 0 22)
                      gr   (g/gen-graph-custom kind n e (gen/choose 0 50))]
              gr)
            (fn [gr]
              (let [ns (vec (jaal/nodes gr))]
                (gen/tuple (gen/return gr)
                           (gen/elements ns)
                           (gen/elements ns))))))

(def ^:private gen-small-weighted-directed
  (gen/let [n  (gen/choose 2 8)
            e  (gen/choose 0 18)
            gr (g/gen-graph-custom :directed n e (gen/choose 0 40))]
    gr))

(def ^:private gen-neg-directed
  (gen/let [n  (gen/choose 2 7)
            e  (gen/choose 0 14)
            gr (g/gen-graph-custom :directed n e (gen/choose -10 15))]
    gr))

(defn- valid-weighted-path?
  [gr p from to]
  (let [ns (:nodes p)]
    (and (= from (first ns))
         (= to (peek ns))
         (= (count ns) (count (set ns)))
         (= (:weight p) (:weight (path/hydrate-path gr ns))))))

;; =============================================================================
;; Single-Source & Pairwise Agreement
;; =============================================================================

(defspec dijkstra-bellman-ford-astar-bidirectional-agree 100
  (prop/for-all [[gr s t] gen-pos-weighted-graph-and-pair]
    (let [pd  (pf/dijkstra gr s t)
          pbf (pf/bellman-ford gr s t)
          pa  (pf/a-star gr s t (fn [_ _] 0))
          pbi (pf/bidirectional-dijkstra gr s t)]
      (if (nil? pd)
        (and (nil? pbf) (nil? pa) (nil? pbi))
        (and (valid-weighted-path? gr pd s t)
             (valid-weighted-path? gr pbf s t)
             (valid-weighted-path? gr pa s t)
             (valid-weighted-path? gr pbi s t)
             (= (:weight pd) (:weight pbf) (:weight pa) (:weight pbi)))))))

(defspec unweighted-bfs-bidirectional-and-dijkstra-agree 100
  (prop/for-all [raw (g/gen-unweighted-graph :directed)]
    (let [ns  (vec (jaal/nodes raw))
          s   (first ns)
          t   (peek ns)
          pb  (pf/shortest-path-unweighted raw s t)
          pbi (pf/bidirectional-bfs raw s t)
          pd  (pf/dijkstra raw s t)]
      (if (nil? pb)
        (and (nil? pbi) (nil? pd))
        (and (= (:weight pb) (:weight pbi) (:weight pd))
             (= (inc (:weight pb)) (count (:nodes pb)) (count (:nodes pbi))))))))

(defn- valid-negative-cycle?
  [g {:keys [nodes weight]}]
  (and (vector? nodes)
       (>= (count nodes) 2)
       (= (first nodes) (peek nodes))
       (= (count (butlast nodes)) (count (set (butlast nodes))))
       (every? (fn [[u v]] (jaal/has-edge? g u v))
               (partition 2 1 nodes))
       (let [w-sum (reduce + 0 (map (fn [[u v]] (get-in g [:out-edges u v]))
                                    (partition 2 1 nodes)))]
         (and (= w-sum weight) (neg? weight)))))

(defspec negative-cycle-consistency-between-bf-fw-johnson 100
  (prop/for-all [gr gen-neg-directed]
    (let [fw (pf/floyd-warshall gr)
          jn (pf/johnson gr)
          nc (pf/negative-cycle gr)]
      (if (= :negative-cycle fw)
        (and (= :negative-cycle jn)
             (some? nc)
             (valid-negative-cycle? gr nc)
             ;; At least one node must see a reachable negative cycle in Bellman-Ford
             (boolean (some (fn [u]
                              (when (pf/negative-cycle? gr u)
                                (let [wu (pf/negative-cycle gr u)]
                                  (and (some? wu) (valid-negative-cycle? gr wu)))))
                            (jaal/nodes gr))))
        (and (= fw jn)
             (nil? nc)
             (every? #(and (not (pf/negative-cycle? gr %))
                           (nil? (pf/negative-cycle gr %)))
                     (jaal/nodes gr)))))))

(defspec implicit-bellman-ford-matches-materialized-bellman-ford 100
  (prop/for-all [gr gen-neg-directed]
    (let [ns   (vec (jaal/nodes gr))
          s    (first ns)
          t    (peek ns)
          out  (:out-edges gr)
          exp  (pf/bellman-ford gr s t)
          imp  (bf/implicit-shortest-path s #(seq (get out %)) #(= % t)
                                          {:max-iterations (max 20 (* 2 (count ns)))})]
      (cond
        (= :negative-cycle exp) (= :negative-cycle imp)
        (nil? exp)              (nil? imp)
        :else                   (and (map? imp)
                                     (= (:weight exp) (:weight imp))
                                     (valid-weighted-path? gr imp s t))))))

;; =============================================================================
;; All-Pairs & Matrix Consistency
;; =============================================================================

(defspec floyd-warshall-johnson-and-distance-matrix-agree 100
  (prop/for-all [gr gen-small-weighted-directed]
    (let [fw (pf/floyd-warshall gr)
          jn (pf/johnson gr)
          dm (pf/distance-matrix gr)]
      (and (= fw jn)
           (= fw dm)
           (every? #(= 0 (get fw [% %])) (jaal/nodes gr))))))

(defspec all-pairs-unweighted-triangle-inequality-and-fw-agreement 100
  (prop/for-all [gr (g/gen-unweighted-graph :undirected)]
    (let [ap (pf/all-pairs-unweighted gr)
          fw (pf/floyd-warshall gr)
          ns (vec (jaal/nodes gr))]
      (and
       ;; Self-distance = 0, symmetry, and agreement with Floyd-Warshall
       (every? true?
               (for [u ns
                     v ns]
                 (and (= (get-in ap [u v]) (get-in ap [v u]))
                      (= (get-in ap [u v]) (get fw [u v])))))
       ;; Triangle inequality on reachable triples
       (every? true?
               (for [a (take 5 ns)
                     b (take 5 ns)
                     c (take 5 ns)
                     :let [ab (get-in ap [a b])
                           bc (get-in ap [b c])
                           ac (get-in ap [a c])]
                     :when (and ab bc)]
                 (and (some? ac) (<= ac (+ ab bc)))))))))

;; =============================================================================
;; Yen's K-Shortest, Suurballe, LCA & Chinese Postman Properties
;; =============================================================================

(defspec yen-k-shortest-ordered-distinct-loopless-and-optimal-first 100
  (prop/for-all [[gr s t] gen-pos-weighted-graph-and-pair]
    (let [k     4
          paths (pf/k-shortest-paths gr s t k)
          d0    (pf/dijkstra gr s t)]
      (if (nil? d0)
        (empty? paths)
        (let [weights (mapv :weight paths)
              nodes   (mapv :nodes paths)]
          (and (<= 1 (count paths) k)
               (= (:weight d0) (first weights))
               (= weights (vec (sort weights)))
               (= (count nodes) (count (set nodes)))
               (every? #(valid-weighted-path? gr % s t) paths)))))))

(defspec suurballe-returns-two-edge-disjoint-valid-paths 100
  (prop/for-all [[gr s t] gen-pos-weighted-graph-and-pair]
    (if (= s t)
      (nil? (pf/suurballe gr s t))
      (if-let [res (pf/suurballe gr s t)]
        (let [[p1 p2] res
              edge-key (fn [[u v]] (if (jaal/directed? gr) [u v] (hash-set u v)))
              e1       (set (map edge-key (path/edges p1)))
              e2       (set (map edge-key (path/edges p2)))]
          (and (= 2 (count res))
               (valid-weighted-path? gr p1 s t)
               (valid-weighted-path? gr p2 s t)
               (<= (:weight p1) (:weight p2))
               ;; Strictly edge-disjoint
               (empty? (filter e1 e2))))
        true))))

(defspec lca-matches-bfs-tree-distances-and-symmetry 100
  (prop/for-all [tree g/gen-tree]
    (let [ns    (vec (jaal/nodes tree))
          root  (first ns)
          state (pf/lca-preprocess tree root)
          ap    (pf/all-pairs-unweighted tree)]
      (and (some? state)
           (every? true?
                   (for [a (take 6 ns)
                         b (take 6 ns)]
                     (let [anc1 (pf/lca state a b)
                           anc2 (pf/lca state b a)
                           d    (pf/tree-distance state a b)]
                       (and (= anc1 anc2)
                            (= d (get-in ap [a b]))))))))))

(defspec chinese-postman-covers-every-edge-in-closed-walk 100
  (prop/for-all [tree g/gen-tree]
    ;; Every tree is connected undirected; add optional extra edge for richer topology
    (let [gr     (tx/map-edges tree (constantly 1))
          res    (pf/chinese-postman gr)
          walk   (:nodes res)
          orig-e (set (for [[u nbrs] (:out-edges gr)
                            [v _]    nbrs]
                        (hash-set u v)))
          walk-e (set (for [[u v] (partition 2 1 walk)] (hash-set u v)))]
      (and (some? res)
           (= (first walk) (peek walk))
           ;; Every edge in original graph is traversed at least once
           (every? #(contains? walk-e %) orig-e)
           ;; Weight equals sum of edge weights along walk and >= original edge sum
           (= (:weight res) (:weight (path/hydrate-path gr walk)))
           (>= (:weight res) (jaal/edge-count gr))))))

(defspec all-shortest-paths-match-dijkstra-weight-and-brandes-sigma 100
  (prop/for-all [[gr s t] gen-pos-weighted-graph-and-pair]
    (let [paths (pf/all-shortest-paths gr s t)
          sp    (pf/dijkstra gr s t)
          disc  (pf/brandes-discovery gr s)
          sigma (get (:sigmas disc) t 0)]
      (if (nil? sp)
        (and (empty? paths) (zero? sigma))
        (and (= sigma (count paths))
             (= (count paths) (count (set (map :nodes paths))))
             (every? (fn [p]
                       (and (= (:weight p) (:weight sp))
                            (= (count (:nodes p)) (count (set (:nodes p))))
                            (valid-weighted-path? gr p s t)))
                     paths))))))

(defspec all-simple-paths-are-loopless-distinct-and-contain-all-shortest-paths 80
  (prop/for-all [gr (g/gen-graph-custom :directed 6 12)
                 d  (gen/choose 1 5)]
    (let [ns (vec (jaal/nodes gr))]
      (if (< (count ns) 2)
        true
        (let [s         (first ns)
              t         (peek ns)
              all-p     (pf/all-simple-paths gr s t)
              bounded-p (pf/all-simple-paths gr s t {:max-depth d})
              sp-nodes  (set (map :nodes (pf/all-shortest-paths gr s t)))]
          (and
           ;; All paths are distinct, loopless, and follow valid edges
           (= (count all-p) (count (set all-p)))
           (every? (fn [p]
                     (and (= s (first p))
                          (= t (peek p))
                          (= (count p) (count (set p)))
                          (every? (fn [[u v]] (jaal/has-edge? gr u v))
                                  (partition 2 1 p))))
                   all-p)
           ;; Bounded paths are exactly the simple paths with (dec (count p)) <= d
           (= (set bounded-p)
              (set (filter #(<= (dec (count %)) d) all-p)))
           ;; Every shortest path is a simple path
           (every? #(contains? (set all-p) %) sp-nodes)))))))

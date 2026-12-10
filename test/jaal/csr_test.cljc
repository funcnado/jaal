(ns jaal.csr-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.centrality :as cent]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.generator.classic :as classic]
            [jaal.pathfinding :as pf]
            [jaal.traversal :as trav]))

(defn- approx=
  ([a b] (approx= a b 1e-6))
  ([a b eps] (<= (abs (- (double a) (double b))) (double eps))))

(defn- maps-approx=
  [m1 m2 eps]
  (and (= (set (keys m1)) (set (keys m2)))
       (every? (fn [k] (approx= (get m1 k) (get m2 k) eps)) (keys m1))))

(deftest csr-construction-and-roundtrip-test
  (testing "empty directed and undirected graphs"
    (let [cd (csr/from-graph (jaal/directed))
          cu (csr/from-graph (jaal/undirected))]
      (is (csr/csr? cd))
      (is (not (csr/csr? (jaal/directed))))
      (is (csr/directed? cd))
      (is (csr/undirected? cu))
      (is (csr/dense? cd))
      (is (csr/bidirectional? cd))
      (is (csr/bidirectional? cu))
      (is (= 0 (csr/order cd) (csr/node-count cd) (csr/edge-count cd)))
      (is (= () (csr/nodes cd)))
      (is (not (csr/has-node? cd 0)))
      (is (not (csr/has-edge? cd 0 0)))
      (is (= (jaal/directed) (csr/to-graph cd)))
      (is (= (jaal/undirected) (csr/to-graph cu)))))

  (testing "from-graph and to-graph with dense integer IDs, weights, self-loops, and isolated nodes"
    (let [g (-> (jaal/directed)
                (jaal/add-node 0)
                (jaal/add-node 1)
                (jaal/add-node 2)
                (jaal/add-node 3)
                (jaal/add-edges [[0 2 4.5] [0 1 1.5] [1 1 2.0] [2 0 3.0]]))
          c (csr/from-graph g)]
      (is (csr/dense? c))
      (is (csr/weighted? c))
      (is (= 4 (csr/order c)))
      (is (= 4 (csr/edge-count c)))
      (is (= [0 1 2 3] (vec (csr/nodes c))))
      (is (= [1 2] (csr/successor-ids c 0)))
      (is (= {1 1.5 2 4.5} (csr/successors c 0)))
      (is (= {2 3.0} (csr/predecessors c 0)))
      (is (= {1 1.5 2 4.5} (csr/neighbors c 0)))
      (is (= 2 (csr/out-degree c 0)))
      (is (= 1 (csr/in-degree c 0)))
      (is (= 0 (csr/out-degree c 3)))
      (is (csr/has-edge? c 0 2))
      (is (csr/has-edge? c 1 1))
      (is (not (csr/has-edge? c 3 0)))
      (is (= 4.5 (csr/edge-weight c 0 2)))
      (is (nil? (csr/edge-weight c 3 0)))
      (is (= :missing (csr/edge-weight c 3 0 :missing)))
      (is (= g (csr/to-graph c)))))

  (testing "from-graph with arbitrary keyword IDs and undirected self-loop edge counting"
    (let [g (-> (jaal/undirected)
                (jaal/add-node :isolated)
                (jaal/add-edges [[:a :b 2.0] [:b :c 5.0] [:a :a 7.0]]))
          c (csr/from-graph g)]
      (is (not (csr/dense? c)))
      (is (= 4 (csr/order c)))
      (is (= 3 (csr/edge-count c)))
      (is (csr/has-node? c :isolated))
      (is (not (csr/has-node? c :nope)))
      (is (= :a (csr/idx->node c (csr/node->idx c :a))))
      (is (= {:a 7.0 :b 2.0} (csr/neighbors c :a)))
      (is (= {:a 2.0 :c 5.0} (csr/successors c :b)))
      (is (= {:a 2.0 :c 5.0} (csr/predecessors c :b)))
      (is (= g (csr/to-graph c)))))

  (testing "unweighted CSR and :weight-fn extractor"
    (let [g-map (jaal/from-edges :directed [[:a :b {:cost 10}] [:b :c {:cost 20}]])
          c-unw (csr/from-graph g-map)
          c-w   (csr/from-graph g-map {:weight-fn :cost})
          c-off (csr/from-graph (jaal/from-edges :directed [[0 1 5]]) {:weighted? false})]
      (is (not (csr/weighted? c-unw)))
      (is (= 1 (csr/edge-weight c-unw :a :b)))
      (is (csr/weighted? c-w))
      (is (= 10.0 (csr/edge-weight c-w :a :b)))
      (is (not (csr/weighted? c-off)))
      (is (= 1 (csr/edge-weight c-off 0 1)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (csr/from-graph g-map {:weighted? true}))))))

(deftest csr-from-edges-dedup-and-large-degree-sort-test
  (testing "dense from-edges with duplicate overwrite (last-edge-wins) and high-degree merge sort"
    ;; 40 neighbors (> 24 threshold) in reverse order with duplicate updates
    (let [edges (concat
                 (for [v (range 40 0 -1)] [0 v (double v)])
                 [[0 5 999.0] [0 30 777.0] [0 1 111.0]])
          c     (csr/from-edges :directed 41 edges)]
      (is (csr/dense? c))
      (is (csr/weighted? c))
      (is (= 41 (csr/order c)))
      (is (= 40 (csr/edge-count c)))
      (is (= (vec (range 1 41)) (csr/successor-ids c 0)))
      (is (= 111.0 (csr/edge-weight c 0 1)))
      (is (= 999.0 (csr/edge-weight c 0 5)))
      (is (= 777.0 (csr/edge-weight c 0 30)))
      (is (= 12.0 (csr/edge-weight c 0 12)))))

  (testing "arbitrary-ID from-edges with :nodes for isolated vertices"
    (let [c (csr/from-edges :undirected [[:x :y] [:y :z] [:x :y]] {:nodes [:solo :x]})]
      (is (not (csr/weighted? c)))
      (is (= 4 (csr/order c)))
      (is (= 2 (csr/edge-count c)))
      (is (csr/has-node? c :solo))
      (is (= 0 (csr/out-degree c :solo)))
      (is (csr/has-edge? c :x :y))
      (is (csr/has-edge? c :y :x))))

  (testing "out-of-range dense endpoint throws"
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (csr/from-edges :directed 3 [[0 3]])))
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (csr/from-edges :directed 3 [[-1 0]])))))

(deftest csr-transpose-bidirectional-and-equality-test
  (testing "unidirectional directed CSR, ensure-bidirectional, and O(1) transpose"
    (let [c-uni (csr/from-edges :directed 4 [[0 1 2.0] [1 2 3.0] [2 3 4.0]] {:bidirectional? false})
          c-bi  (csr/ensure-bidirectional c-uni)
          c-tr  (csr/transpose c-uni)]
      (is (not (csr/bidirectional? c-uni)))
      (is (csr/bidirectional? c-bi))
      (is (identical? c-bi (csr/ensure-bidirectional c-bi)))
      (is (= 1 (csr/in-degree c-uni 2)))
      (is (= {1 3.0} (csr/predecessors c-uni 2)))
      (is (csr/has-edge? c-tr 3 2))
      (is (not (csr/has-edge? c-tr 2 3)))
      (is (= 4.0 (csr/edge-weight c-tr 3 2)))
      (is (csr/equiv? c-bi (csr/transpose c-tr)))))

  (testing "structural equality (equiv? everywhere; = and hash on JVM & CLJS)"
    (let [c1 (csr/from-edges :directed 3 [[0 1 2.5] [1 2 4.0]])
          c2 (csr/from-edges :directed 3 [[1 2 4.0] [0 1 2.5]])
          c3 (csr/from-edges :directed 3 [[0 1 2.5] [1 2 5.0]])]
      (is (csr/equiv? c1 c2))
      (is (not (csr/equiv? c1 c3)))
      #?(:bb nil
         :default
         (testing "value equality and hash on JVM and CLJS"
           (is (= c1 c2))
           (is (not= c1 c3))
           (is (= (hash c1) (hash c2))))))))

(deftest csr-common-neighbors-test
  (let [c (csr/from-edges :undirected [[:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:b :e] [:c :e]])]
    (is (= 2 (csr/common-neighbor-count c :a :b)))
    (is (= #{:c :d} (set (csr/common-neighbors c :a :b))))
    (is (= 2 (csr/common-neighbor-count c :a :e)))
    (is (= #{:b :c} (set (csr/common-neighbors c :a :e))))
    (is (= 0 (csr/common-neighbor-count c :a :missing)))
    (is (= [] (csr/common-neighbors c :a :missing)))))

(deftest csr-traversal-fast-paths-test
  (let [g (jaal/from-edges :directed [[:a :b] [:a :c] [:b :d] [:c :d] [:d :e] [:f :g]])
        c (csr/from-graph g)]
    (is (= (set (trav/bfs g :a)) (set (trav/bfs c :a))))
    (is (= :a (first (trav/bfs c :a))))
    (is (= [] (trav/bfs c :missing)))
    (is (= (set (trav/dfs g :a)) (set (trav/dfs c :a))))
    (is (= :a (first (trav/dfs c :a))))
    (is (= [] (trav/dfs c :missing)))
    (is (= (count (trav/find-path g :a :e)) (count (trav/find-path c :a :e))))
    (is (= [:a] (trav/find-path c :a :a)))
    (is (nil? (trav/find-path c :a :f)))
    (is (trav/reachable? c :a :e))
    (is (not (trav/reachable? c :a :f)))
    (is (= 5 (count (trav/walk c :a :bfs))))
    (is (= :d (last (trav/walk-until c :a :bfs #(= % :d)))))
    (is (= [:a :b] (take 2 (trav/random-walk c :a 3 {:seed 42}))))
    (let [order (trav/topological-sort c)
          pos   (zipmap order (range))]
      (is (= 7 (count order)))
      (is (< (pos :a) (pos :b)))
      (is (< (pos :a) (pos :c)))
      (is (< (pos :b) (pos :d)))
      (is (< (pos :c) (pos :d)))
      (is (< (pos :d) (pos :e)))
      (is (< (pos :f) (pos :g)))))

  (testing "topological-sort on cyclic and undirected CSR"
    (is (nil? (trav/topological-sort (csr/from-edges :directed 3 [[0 1] [1 2] [2 0]]))))
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (trav/topological-sort (csr/from-edges :undirected 2 [[0 1]]))))))

(deftest csr-pathfinding-fast-paths-test
  (testing "weighted CSR dijkstra and single-source-distances"
    (let [g (jaal/from-edges :directed [[0 1 10] [0 2 3] [2 1 4] [1 3 2] [2 3 8] [4 5 1]])
          c (csr/from-graph g)]
      (let [p-g (pf/dijkstra g 0 3)
            p-c (pf/dijkstra c 0 3)]
        (is (= (:nodes p-g) (:nodes p-c)))
        (is (approx= (:weight p-g) (:weight p-c))))
      (is (= {:nodes [0] :weight 0.0} (pf/dijkstra c 0 0)))
      (is (nil? (pf/dijkstra c 0 5)))
      (is (maps-approx= (pf/single-source-distances g 0)
                        (pf/single-source-distances c 0)
                        1e-9))
      (is (= {} (pf/single-source-distances c 99)))))

  (testing "unweighted CSR dijkstra, single-source-distances, and shortest-path-unweighted"
    (let [c (csr/from-edges :undirected 5 [[0 1] [1 2] [2 3] [0 4] [4 3]])]
      (is (= 2 (:weight (pf/dijkstra c 0 3))))
      (is (= 2 (:weight (pf/shortest-path-unweighted c 0 3))))
      (is (= {0 0 1 1 4 1 2 2 3 2} (pf/single-source-distances c 0)))))

  (testing "custom semiring opts fallback works on CSRGraph"
    (let [c (csr/from-edges :directed [[:a :b 0.5] [:b :c 0.5] [:a :c 0.1]])
          p (pf/dijkstra c :a :c {:zero 1.0 :add * :compare #(compare %2 %1)})]
      (is (= [:a :b :c] (:nodes p)))
      (is (approx= 0.25 (:weight p))))))

(deftest csr-centrality-fast-paths-test
  (let [g   (-> (classic/barbell 5 2)
                (jaal/add-node 99))
        c   (csr/from-graph g)
        gd  (jaal/from-edges :directed [[:a :b] [:b :c] [:c :a] [:c :d] [:d :a] [:e :a]])
        cd  (csr/from-graph gd)
        cd1 (csr/from-graph gd {:bidirectional? false})]
    (is (maps-approx= (cent/degree g) (cent/degree c) 1e-9))
    (is (maps-approx= (cent/degree gd {:mode :in}) (cent/degree cd {:mode :in}) 1e-9))
    (is (maps-approx= (cent/degree gd {:mode :out}) (cent/degree cd {:mode :out}) 1e-9))
    (is (maps-approx= (cent/degree gd {:mode :total}) (cent/degree cd1 {:mode :total}) 1e-9))
    (is (maps-approx= (cent/pagerank g) (cent/pagerank c) 1e-6))
    (is (maps-approx= (cent/pagerank gd) (cent/pagerank cd) 1e-6))
    (is (maps-approx= (cent/pagerank gd) (cent/pagerank cd1) 1e-6))
    (let [hg (cent/hits gd)
          hc (cent/hits cd)]
      (is (maps-approx= (:hubs hg) (:hubs hc) 1e-6))
      (is (maps-approx= (:authorities hg) (:authorities hc) 1e-6)))
    (is (maps-approx= (cent/eigenvector gd) (cent/eigenvector cd) 1e-6))
    (is (maps-approx= (cent/alpha gd {:exo {:a 2.0 :b 1.0}})
                      (cent/alpha cd {:exo {:a 2.0 :b 1.0}})
                      1e-6))
    (is (maps-approx= (cent/katz gd) (cent/katz cd) 1e-6))
    (is (maps-approx= (cent/closeness gd) (cent/closeness cd) 1e-6))
    (is (maps-approx= (cent/harmonic gd) (cent/harmonic cd) 1e-6))))

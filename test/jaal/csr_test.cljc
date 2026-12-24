(ns jaal.csr-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.centrality :as cent]
            [jaal.community :as comm]
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.flow :as flow]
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

(deftest csr-connectivity-fast-paths-test
  (testing "connected / weakly-connected components and connected?"
    (let [gu (-> (jaal/undirected)
                 (jaal/add-node :solo)
                 (jaal/add-edges [[:a :b] [:b :c] [:d :e]]))
          cu (csr/from-graph gu)
          gd (-> (jaal/directed)
                 (jaal/add-node 5)
                 (jaal/add-edges [[0 1] [2 1] [3 4]]))
          cd (csr/from-graph gd {:bidirectional? false})]
      (is (= (set (map set (conn/connected-components gu)))
             (set (map set (conn/connected-components cu)))))
      (is (= (set (map set (conn/weakly-connected-components gd)))
             (set (map set (conn/weakly-connected-components cd)))))
      (is (not (conn/connected? cu)))
      (is (conn/connected? (csr/from-edges :undirected 3 [[0 1] [1 2]])))
      (is (conn/connected? (csr/from-edges :directed 0 [])))))

  (testing "Tarjan, Kosaraju, and condensation on directed CSR"
    (let [g  (-> (jaal/directed)
                 (jaal/add-node :z)
                 (jaal/add-edges [[:a :b] [:b :c] [:c :a]
                                  [:c :d] [:d :e] [:e :d]
                                  [:e :f]]))
          c  (csr/from-graph g)
          c1 (csr/from-graph g {:bidirectional? false})
          tg (set (map set (conn/tarjan g)))
          tc (set (map set (conn/tarjan c)))
          kc (set (map set (conn/kosaraju c1)))]
      (is (= tg tc))
      (is (= tg kc))
      (let [cg (conn/condensation g)
            cc (conn/condensation c)]
        (is (= (count (:sccs cg)) (count (:sccs cc))))
        (is (= (set (map set (:sccs cg))) (set (map set (:sccs cc)))))
        (is (= (jaal/edge-count (:graph (:dag cg)))
               (jaal/edge-count (:graph (:dag cc))))))))

  (testing "bridges, articulation points, biconnected components, and block-cut-tree"
    (let [g (-> (classic/barbell 4 2)
                (jaal/add-edge 0 0 1)
                (jaal/add-node 99))
          c (csr/from-graph g)
          bg (conn/bridges-and-articulation-points g)
          bc (conn/bridges-and-articulation-points c)]
      (is (= (set (map set (:bridges bg)))
             (set (map set (:bridges bc)))))
      (is (= (:articulation-points bg) (:articulation-points bc)))
      (is (= (set (conn/biconnected-components g))
             (set (conn/biconnected-components c))))
      (is (= (:cut-vertices (conn/block-cut-tree g))
             (:cut-vertices (conn/block-cut-tree c))))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (conn/bridges (csr/from-edges :directed 2 [[0 1]]))))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (conn/biconnected-components (csr/from-edges :directed 2 [[0 1]]))))))

  (testing "k-core, core-numbers, degeneracy, and shell-decomposition"
    (let [g (-> (classic/barbell 5 2)
                (jaal/add-edge 0 0 1)
                (jaal/add-node 50))
          c (csr/from-graph g)]
      (is (= (conn/core-numbers g) (conn/core-numbers c)))
      (is (= (conn/degeneracy g) (conn/degeneracy c)))
      (is (= (conn/shell-decomposition g) (conn/shell-decomposition c)))
      (let [kg (conn/k-core g 3)
            kc (conn/k-core c 3)]
        (is (= (set (jaal/nodes kg)) (set (jaal/nodes kc))))
        (is (= (jaal/edge-count kg) (jaal/edge-count kc))))
      (is (= {} (conn/core-numbers (csr/from-edges :undirected 0 []))))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (conn/core-numbers (csr/from-edges :directed 2 [[0 1]]))))))

  (testing "reachability counts and estimates on acyclic and cyclic CSR"
    (let [dag-g (jaal/from-edges :directed [[:a :b] [:a :c] [:b :d] [:c :d]])
          dag-c (csr/from-graph dag-g)
          cyc-g (jaal/from-edges :directed [[0 1] [1 2] [2 0] [2 3]])
          cyc-c (csr/from-graph cyc-g)]
      (is (= (conn/reachability-counts dag-g :descendants)
             (conn/reachability-counts dag-c :descendants)))
      (is (= (conn/reachability-counts dag-g :ancestors)
             (conn/reachability-counts dag-c :ancestors)))
      (is (= (conn/reachability-counts cyc-g :descendants)
             (conn/reachability-counts cyc-c :descendants)))
      (is (= (set (keys (conn/reachability-counts-estimate cyc-g :descendants)))
             (set (keys (conn/reachability-counts-estimate cyc-c :descendants))))))))

(deftest csr-flow-fast-paths-test
  (testing "Dinic, Edmonds-Karp, Push-Relabel, and s-t min-cut on weighted & unweighted CSR"
    (let [g  (jaal/from-edges :directed [[:s :a 10] [:s :b 5] [:a :b 15]
                                         [:a :t 10] [:b :t 10] [:a :a 7]])
          c  (csr/from-graph g)
          cu (csr/from-edges :directed 4 [[0 1] [0 2] [1 3] [2 3]])]
      (is (approx= (:max-flow (flow/dinic g :s :t))
                   (:max-flow (flow/dinic c :s :t))
                   1e-9))
      (is (approx= (:max-flow (flow/edmonds-karp g :s :t))
                   (:max-flow (flow/edmonds-karp c :s :t))
                   1e-9))
      (is (approx= (:max-flow (flow/push-relabel g :s :t))
                   (:max-flow (flow/push-relabel c :s :t))
                   1e-9))
      (is (= 2 (:max-flow (flow/max-flow cu 0 3))))
      (is (= 0 (:max-flow (flow/dinic c :s :s))))
      (is (= 0 (:max-flow (flow/dinic c :s :missing))))
      (let [mc-g (flow/s-t-min-cut g :s :t)
            mc-c (flow/s-t-min-cut c :s :t)]
        (is (approx= (:cut-value mc-g) (:cut-value mc-c) 1e-9))
        (is (= (set (jaal/nodes g)) (into (:source-side mc-c) (:sink-side mc-c)))))))

  (testing "Stoer-Wagner, Karger-Stein, and Gomory-Hu tree on undirected CSR"
    (let [g (jaal/from-edges :undirected [[:a :b 3] [:b :c 3] [:a :c 3]
                                          [:c :d 1]
                                          [:d :e 4] [:e :f 4] [:d :f 4]])
          c (csr/from-graph g)]
      (is (approx= (:cut-value (flow/stoer-wagner g))
                   (:cut-value (flow/stoer-wagner c))
                   1e-9))
      (is (approx= 1.0 (:cut-value (flow/karger-stein c {:seed 42 :trials 8})) 1e-9))
      (let [gh-g (flow/gomory-hu-tree g)
            gh-c (flow/gomory-hu-tree c)]
        (is (approx= (flow/min-cut-query gh-g :a :f)
                     (flow/min-cut-query gh-c :a :f)
                     1e-9))
        (is (approx= (flow/min-cut-query gh-g :a :b)
                     (flow/min-cut-query gh-c :a :b)
                     1e-9)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (flow/stoer-wagner (csr/from-edges :directed 2 [[0 1]]))))))

  (testing "min-cost flow with custom extractors on CSRGraph"
    (let [c       (csr/from-edges :directed 3 [[0 1 5.0] [1 2 5.0] [0 2 2.0]])
          demands {0 -4 1 0 2 4}
          costs   (fn [w] (if (= w 2.0) 1.0 2.0))
          ssp     (flow/successive-shortest-path c demands identity costs)
          nsx     (flow/network-simplex c demands identity costs)]
      (is (some? ssp))
      (is (some? nsx))
      (is (approx= (:cost ssp) (:cost nsx) 1e-9)))))

(deftest csr-community-fast-paths-test
  (testing "triangles, clustering, transitivity, density, and modularity on undirected & directed CSR"
    (let [gu (-> (classic/barbell 5 2)
                 (jaal/add-edge 0 0 1)
                 (jaal/add-node 99))
          cu (csr/from-graph gu)
          gd (jaal/from-edges :directed [[:a :b 2.0] [:b :c 3.0] [:c :a 1.0]
                                         [:a :c 4.0] [:c :d 5.0] [:a :a 2.0]])
          cd (csr/from-graph gd)
          part {0 0 1 0 2 0 3 0 4 0 5 1 6 1 7 1 8 1 9 1 10 1 11 1 99 2}
          part-d {:a 0 :b 0 :c 0 :d 1}]
      (is (= (comm/triangles-per-node gu) (comm/triangles-per-node cu)))
      (is (= (comm/count-triangles gu) (comm/count-triangles cu)))
      (is (approx= (comm/clustering-coefficient gu 0) (comm/clustering-coefficient cu 0) 1e-9))
      (is (approx= (comm/clustering-coefficient gu 99) (comm/clustering-coefficient cu 99) 1e-9))
      (is (= 0.0 (comm/clustering-coefficient cu :missing)))
      (is (approx= (comm/average-clustering-coefficient gu)
                   (comm/average-clustering-coefficient cu)
                   1e-9))
      (is (approx= (comm/transitivity gu) (comm/transitivity cu) 1e-9))
      (is (approx= (comm/density gu) (comm/density cu) 1e-9))
      (is (approx= (comm/community-density gu #{0 1 2 3 4})
                   (comm/community-density cu #{0 1 2 3 4})
                   1e-9))
      (is (approx= (comm/modularity gu part) (comm/modularity cu part) 1e-9))
      (is (approx= (comm/modularity gu part {:resolution 1.5})
                   (comm/modularity cu part {:resolution 1.5})
                   1e-9))
      ;; Directed CSR parity
      (is (= (comm/triangles-per-node gd) (comm/triangles-per-node cd)))
      (is (= (comm/count-triangles gd) (comm/count-triangles cd)))
      (is (approx= (comm/average-clustering-coefficient gd)
                   (comm/average-clustering-coefficient cd)
                   1e-9))
      (is (approx= (comm/transitivity gd) (comm/transitivity cd) 1e-9))
      (is (approx= (comm/density gd) (comm/density cd) 1e-9))
      (is (approx= (comm/modularity gd part-d) (comm/modularity cd part-d) 1e-9))))

  (testing "label-propagation, Louvain, and Leiden on CSRGraph"
    (let [g (classic/barbell 6 1)
          c (csr/from-graph g)
          lpa-c (comm/label-propagation c {:seed 7})
          lou-c (comm/louvain c {:seed 7})
          lei-c (comm/leiden c {:seed 7})]
      (is (= (set (jaal/nodes g)) (set (keys (:assignments lpa-c)))))
      (is (= (set (jaal/nodes g)) (set (keys (:assignments lou-c)))))
      (is (= (set (jaal/nodes g)) (set (keys (:assignments lei-c)))))
      (is (> (comm/modularity c lou-c) 0.35))
      (is (> (comm/modularity c lei-c) 0.35))
      (is (= (comm/for-node lou-c 0) (comm/for-node lou-c 1)))
      (is (not= (comm/for-node lou-c 0) (comm/for-node lou-c 7)))
      (is (= (comm/for-node lei-c 0) (comm/for-node lei-c 1)))
      (is (not= (comm/for-node lei-c 0) (comm/for-node lei-c 7)))
      ;; Hierarchical levels
      (is (pos? (count (:levels (comm/louvain-hierarchical c {:seed 7})))))
      (is (pos? (count (:levels (comm/leiden-hierarchical c {:seed 7})))))
      ;; Empty and edgeless CSR
      (let [empty-c (csr/from-edges :undirected 0 [])
            iso-c   (csr/from-edges :undirected 3 [])]
        (is (= 0 (:num-communities (comm/label-propagation empty-c {:seed 1}))))
        (is (= 0 (:num-communities (comm/louvain empty-c {:seed 1}))))
        (is (= 0 (:num-communities (comm/leiden empty-c {:seed 1}))))
        (is (= 3 (:num-communities (comm/louvain iso-c {:seed 1}))))
        (is (= 3 (:num-communities (comm/leiden iso-c {:seed 1}))))))))

(deftest csr-validation-and-hot-path-regressions-test
  (testing "dense from-edges rejects non-integer and out-of-range endpoints"
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (csr/from-edges :directed 3 [[0 1.7]])))
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (csr/from-edges :directed 3 [[0 4294967297]])))
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (csr/from-edges :directed 3 [[0 "a"]]))))
  (testing "from-graph :auto weights rejects mixed numeric and non-numeric data"
    (let [g (-> (jaal/directed)
                (jaal/add-edge :a :b 3)
                (jaal/add-edge :b :c {:w 1}))]
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (csr/from-graph g)))
      (is (not (csr/weighted? (csr/from-graph g {:weighted? false}))))))
  (testing "ancestor reachability works on non-bidirectional CSR"
    (let [c  (csr/from-edges :directed 4 [[0 1] [1 2] [2 3]] {:bidirectional? false})
          cb (csr/from-edges :directed 4 [[0 1] [1 2] [2 3]])
          f  conn/reachability-counts]
      (is (= (f cb :ancestors) (f c :ancestors)))))
  (testing "betweenness, edge-betweenness, widest-path, and lexicographical-topological-sort support CSR"
    (let [gu (jaal/from-edges :undirected [[0 1 2] [1 2 5] [0 2 1]])
          cu (csr/from-graph gu)
          gd (jaal/from-edges :directed [[0 2 4] [0 1 10] [1 2 6]])
          cd (csr/from-graph gd)]
      (is (= (cent/betweenness gu) (cent/betweenness cu)))
      (is (= (cent/edge-betweenness gu) (cent/edge-betweenness cu)))
      (is (= (pf/widest-path gd 0 2)
             (update (pf/widest-path cd 0 2) :weight long)))
      (is (= (trav/lexicographical-topological-sort gd)
             (trav/lexicographical-topological-sort cd)))))
  (testing "Graph-only jaal.model operations fail fast on CSRGraph"
    (let [c (csr/from-edges :undirected 3 [[0 1] [1 2]])]
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (jaal/directed? c)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (jaal/undirected? c)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (jaal/order c)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (jaal/nodes c)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (jaal/has-node? c 0))))))

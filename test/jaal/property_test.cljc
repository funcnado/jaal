(ns jaal.property-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.property :as prop]))

(defn- complete-graph
  [n]
  (let [g0 (reduce jaal/add-node (jaal/undirected) (range n))]
    (jaal/add-edges g0 (for [i (range n) j (range (inc i) n)] [i j 1]))))

(defn- complete-bipartite
  [m n]
  (let [g0 (reduce jaal/add-node (jaal/undirected) (range (+ m n)))]
    (jaal/add-edges g0 (for [i (range m) j (range m (+ m n))] [i j 1]))))

(defn- cycle-graph
  [n]
  (jaal/from-edges :undirected
                   (for [i (range n)] [i (mod (inc i) n) 1])))

;; =============================================================================
;; Bipartite
;; =============================================================================

(deftest bipartite-test
  (testing "empty, even cycles, paths, disconnected, and directed bipartite graphs"
    (is (prop/bipartite? (jaal/undirected)))
    (is (= {:left #{} :right #{}} (prop/partition (jaal/undirected))))
    (let [c4   (cycle-graph 4)
          disc (-> (jaal/from-edges :undirected [[1 2] [3 4] [4 5]])
                   (jaal/add-node 99))
          dag  (jaal/from-edges :directed [[1 2] [1 3] [4 2] [4 3]])]
      (is (prop/bipartite? c4))
      (is (prop/bipartite? disc))
      (is (prop/bipartite? dag))
      (let [{:keys [left right]} (prop/partition c4)
            cols                 (prop/two-coloring c4)]
        (is (= #{0 1 2 3} (into left right)))
        (is (= 2 (count left) (count right)))
        (is (not= (get cols 0) (get cols 1))))))

  (testing "odd cycles and self-loops are not bipartite"
    (is (not (prop/bipartite? (cycle-graph 3))))
    (is (not (prop/bipartite? (cycle-graph 5))))
    (is (nil? (prop/partition (cycle-graph 3))))
    (is (nil? (prop/two-coloring (jaal/from-edges :undirected [[1 1]]))))
    (is (not (prop/bipartite? (jaal/from-edges :directed [[1 2] [2 3] [3 1]]))))))

;; =============================================================================
;; Cyclicity
;; =============================================================================

(deftest cyclicity-test
  (testing "directed and undirected acyclic vs cyclic graphs"
    (is (prop/acyclic? (jaal/directed)))
    (is (prop/acyclic? (jaal/undirected)))
    (is (not (prop/cyclic? (jaal/add-node (jaal/undirected) 1))))
    (let [dag   (jaal/from-edges :directed [[1 2] [1 3] [2 4] [3 4]])
          dcyc  (jaal/from-edges :directed [[1 2] [2 3] [3 1]])
          dloop (jaal/from-edges :directed [[1 1]])
          tree  (jaal/from-edges :undirected [[1 2] [2 3] [2 4]])
          ucyc  (jaal/from-edges :undirected [[1 2] [2 3] [3 1]])
          uloop (jaal/from-edges :undirected [[1 1]])]
      (is (prop/acyclic? dag))
      (is (not (prop/cyclic? dag)))
      (is (prop/cyclic? dcyc))
      (is (prop/cyclic? dloop))
      (is (prop/acyclic? tree))
      (is (prop/cyclic? ucyc))
      (is (prop/cyclic? uloop))))

  (testing "Johnson elementary simple-cycles enumeration and :max-cycles"
    (let [dag   (jaal/from-edges :directed [[1 2] [1 3] [2 4] [3 4]])
          dcyc  (jaal/from-edges :directed [[1 2] [2 3] [3 1]])
          dloop (jaal/from-edges :directed [[1 1]])
          ;; Complete directed K4 without self-loops: C(4,2)*1! + C(4,3)*2! + C(4,4)*3! = 20
          dk4   (jaal/from-edges :directed
                                 (for [u (range 4) v (range 4) :when (not= u v)] [u v]))
          ;; Two SCCs + self-loop on shared vertex
          multi (jaal/from-edges :directed [[0 1] [1 0] [1 1] [2 3] [3 4] [4 2] [0 2]])]
      (is (= [] (prop/simple-cycles (jaal/directed))))
      (is (= [] (prop/simple-cycles dag)))
      (is (= [[1]] (prop/simple-cycles dloop)))
      (is (= 1 (count (prop/simple-cycles dcyc))))
      (is (= #{1 2 3} (set (first (prop/simple-cycles dcyc)))))
      (is (= 20 (count (prop/simple-cycles dk4))))
      (is (= 3 (count (prop/simple-cycles multi))))
      (is (= [] (prop/simple-cycles dk4 {:max-cycles 0})))
      (is (= 5 (count (prop/simple-cycles dk4 {:max-cycles 5}))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"directed"
                            (prop/simple-cycles (jaal/undirected))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":max-cycles"
                            (prop/simple-cycles dk4 {:max-cycles -1})))))

  (testing "fundamental cycle-basis and girth"
    (let [tree     (jaal/from-edges :undirected [[1 2] [2 3] [2 4]])
          c5       (cycle-graph 5)
          k4       (complete-graph 4)
          petersen (jaal/from-edges :undirected
                                    [[0 1] [1 2] [2 3] [3 4] [4 0]
                                     [5 7] [7 9] [9 6] [6 8] [8 5]
                                     [0 5] [1 6] [2 7] [3 8] [4 9]])
          disc-lp  (jaal/from-edges :undirected [[0 1] [1 2] [2 0] [3 4] [4 5] [5 3] [6 6]])
          dag      (jaal/from-edges :directed [[0 1] [1 2] [0 2]])
          d2       (jaal/from-edges :directed [[0 1] [1 0] [1 2] [2 0]])
          d3       (jaal/from-edges :directed [[0 1] [1 2] [2 0] [0 3] [3 4] [4 5] [5 0]])
          dloop    (jaal/from-edges :directed [[0 1] [1 1]])]
      ;; cycle-basis
      (is (= [] (prop/cycle-basis (jaal/undirected))))
      (is (= [] (prop/cycle-basis tree)))
      (is (= 1 (count (prop/cycle-basis c5))))
      (is (= 5 (count (first (prop/cycle-basis c5)))))
      (is (= 3 (count (prop/cycle-basis k4))))
      (is (= 6 (count (prop/cycle-basis petersen))))
      (is (= 3 (count (prop/cycle-basis disc-lp))))
      (is (some #(= [6] %) (prop/cycle-basis disc-lp)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"undirected"
                            (prop/cycle-basis dag)))
      ;; girth (undirected & directed)
      (is (nil? (prop/girth (jaal/undirected))))
      (is (nil? (prop/girth tree)))
      (is (nil? (prop/girth dag)))
      (is (= 1 (prop/girth disc-lp)))
      (is (= 1 (prop/girth dloop)))
      (is (= 2 (prop/girth d2)))
      (is (= 3 (prop/girth k4)))
      (is (= 3 (prop/girth d3)))
      (is (= 5 (prop/girth c5)))
      (is (= 5 (prop/girth petersen))))))

;; =============================================================================
;; Eulerian
;; =============================================================================

(deftest eulerian-test
  (testing "empty graph has neither Eulerian circuit nor path"
    (is (not (prop/has-eulerian-circuit? (jaal/undirected))))
    (is (not (prop/has-eulerian-path? (jaal/undirected))))
    (is (nil? (prop/eulerian-circuit (jaal/undirected))))
    (is (nil? (prop/eulerian-path (jaal/undirected)))))

  (testing "undirected Eulerian circuit (including isolated vertex & bowtie)"
    (let [bowtie (jaal/from-edges :undirected
                                  [[:a :b] [:b :c] [:c :a]
                                   [:c :d] [:d :e] [:e :c]])
          with-iso (jaal/add-node (cycle-graph 3) :iso)]
      (is (prop/has-eulerian-circuit? bowtie))
      (is (prop/has-eulerian-path? bowtie))
      (let [c (prop/eulerian-circuit bowtie)]
        (is (= 7 (count c)))
        (is (= (first c) (peek c))))
      ;; Must start on the triangle, not on isolated :iso!
      (let [c2 (prop/eulerian-circuit with-iso)]
        (is (= 4 (count c2)))
        (is (= (first c2) (peek c2))))))

  (testing "undirected semi-Eulerian path and non-Eulerian graphs (K4 / disconnected)"
    (let [path (jaal/from-edges :undirected [[1 2] [2 3] [3 4]])
          k4   (complete-graph 4)
          disc (jaal/from-edges :undirected [[1 2] [2 3] [3 1] [4 5] [5 6] [6 4]])]
      (is (not (prop/has-eulerian-circuit? path)))
      (is (prop/has-eulerian-path? path))
      (is (= 4 (count (prop/eulerian-path path))))
      (is (not (prop/has-eulerian-path? k4)))
      (is (not (prop/has-eulerian-circuit? disc)))
      (is (not (prop/has-eulerian-path? disc)))))

  (testing "directed Eulerian circuit and path"
    (let [dcyc  (jaal/from-edges :directed [[1 2] [2 3] [3 1] [3 4] [4 3]])
          dpath (jaal/from-edges :directed [[1 2] [2 3] [3 2] [2 4]])
          bad   (jaal/from-edges :directed [[1 2] [1 3] [1 4]])]
      (is (prop/has-eulerian-circuit? dcyc))
      (let [c (prop/eulerian-circuit dcyc)]
        (is (= 6 (count c)))
        (is (= (first c) (peek c))))
      (is (not (prop/has-eulerian-circuit? dpath)))
      (is (prop/has-eulerian-path? dpath))
      (let [p (prop/eulerian-path dpath)]
        (is (= 5 (count p)))
        (is (= 1 (first p)))
        (is (= 4 (peek p))))
      (is (not (prop/has-eulerian-path? bad))))))

;; =============================================================================
;; Cliques
;; =============================================================================

(deftest clique-test
  (testing "empty, K4, and bowtie cliques"
    (is (= [] (prop/all-maximal-cliques (jaal/undirected))))
    (is (= #{} (prop/max-clique (jaal/undirected))))
    (let [k4     (complete-graph 4)
          bowtie (jaal/from-edges :undirected
                                  [[1 2] [2 3] [3 1] [3 4] [4 5] [5 3]])]
      (is (= [#{0 1 2 3}] (prop/all-maximal-cliques k4)))
      (is (= #{0 1 2 3} (prop/max-clique k4)))
      (is (= 4 (count (prop/k-cliques k4 3))))
      (is (= 6 (count (prop/k-cliques k4 2))))
      (is (= 4 (count (prop/k-cliques k4 1))))
      (is (= [] (prop/k-cliques k4 0)))
      (is (= [] (prop/k-cliques k4 5)))
      (is (= #{#{1 2 3} #{3 4 5}} (set (prop/all-maximal-cliques bowtie))))
      (is (= 3 (count (prop/max-clique bowtie))))))

  (testing "directed graph throws"
    (doseq [f [prop/all-maximal-cliques prop/max-clique #(prop/k-cliques % 2)]]
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"undirected"
                            (f (jaal/directed)))))))

;; =============================================================================
;; Structural Predicates & Chordality
;; =============================================================================

(deftest structure-test
  (testing "tree, forest, arborescence, branching"
    (let [t      (jaal/from-edges :undirected [[1 2] [1 3] [2 4]])
          f      (jaal/from-edges :undirected [[1 2] [3 4]])
          arb    (jaal/from-edges :directed [[:r :a] [:r :b] [:a :c]])
          ;; Subtle counterexample: n=3, e=2, one in-deg=0, two in-deg=1, yet has 2-cycle!
          fake-a (-> (jaal/from-edges :directed [[2 3] [3 2]])
                     (jaal/add-node 1))
          branch (jaal/from-edges :directed [[1 2] [1 3] [4 5]])]
      (is (prop/tree? t))
      (is (prop/forest? t))
      (is (not (prop/tree? f)))
      (is (prop/forest? f))
      (is (prop/forest? (jaal/undirected)))
      (is (not (prop/tree? (jaal/undirected))))
      (is (not (prop/tree? arb)))
      (is (prop/arborescence? arb))
      (is (= :r (prop/arborescence-root arb)))
      (is (not (prop/arborescence? fake-a)))
      (is (nil? (prop/arborescence-root fake-a)))
      (is (prop/branching? arb))
      (is (prop/branching? branch))
      (is (not (prop/branching? fake-a)))
      (is (not (prop/branching? t)))))

  (testing "complete, regular, minimum-degree, connectivity"
    (let [k4   (complete-graph 4)
          c4   (cycle-graph 4)
          dk3  (jaal/from-edges :directed [[1 2] [2 1] [2 3] [3 2] [1 3] [3 1]])
          dcyc (jaal/from-edges :directed [[1 2] [2 3] [3 1]])
          weak (jaal/from-edges :directed [[1 2] [3 2]])]
      (is (prop/complete? (jaal/undirected)))
      (is (prop/complete? k4))
      (is (prop/complete? dk3))
      (is (not (prop/complete? (jaal/from-edges :undirected [[1 1]]))))
      (is (prop/regular? k4 3))
      (is (prop/regular? c4 2))
      (is (prop/regular? dcyc 1))
      (is (not (prop/regular? weak 1)))
      (is (= 0 (prop/minimum-degree (jaal/undirected))))
      (is (= 3 (prop/minimum-degree k4)))
      (is (= 1 (prop/minimum-degree weak)))
      (is (prop/connected? k4))
      (is (prop/strongly-connected? dcyc))
      (is (not (prop/strongly-connected? weak)))
      (is (prop/weakly-connected? weak))))

  (testing "chordal graphs and perfect elimination ordering"
    (let [tri     (cycle-graph 3)
          diamond (jaal/from-edges :undirected [[1 2] [2 3] [3 4] [4 1] [1 3]])
          c4      (cycle-graph 4)
          c5      (cycle-graph 5)]
      (is (prop/chordal? (jaal/undirected)))
      (is (prop/chordal? tri))
      (is (prop/chordal? diamond))
      (is (= 4 (count (prop/perfect-elimination-ordering diamond))))
      (is (not (prop/chordal? c4)))
      (is (not (prop/chordal? c5)))
      (is (nil? (prop/perfect-elimination-ordering c4)))
      (is (not (prop/chordal? (jaal/directed))))
      ;; Chordal exact coloring, max clique, and max independent set
      (is (= {:chromatic-number 0 :colors {}} (prop/chordal-coloring (jaal/undirected))))
      (is (= #{} (prop/chordal-max-clique (jaal/undirected))))
      (is (= #{} (prop/chordal-max-independent-set (jaal/undirected))))
      (let [dc (prop/chordal-coloring diamond)
            dq (prop/chordal-max-clique diamond)
            di (prop/chordal-max-independent-set diamond)]
        (is (= 3 (:chromatic-number dc)))
        (is (prop/valid-coloring? diamond (:colors dc)))
        (is (= 3 (count dq)))
        (is (= #{2 4} di)))
      (is (nil? (prop/chordal-coloring c4)))
      (is (nil? (prop/chordal-max-clique c4)))
      (is (nil? (prop/chordal-max-independent-set c4)))
      (is (nil? (prop/chordal-coloring (jaal/directed))))
      (is (nil? (prop/chordal-coloring (jaal/from-edges :undirected [[1 1]])))))))

;; =============================================================================
;; Vertex Coloring
;; =============================================================================

(deftest coloring-test
  (testing "empty, edgeless, K4, C5, Petersen, and self-loop"
    (is (= {:chromatic-number 0 :colors {}} (prop/coloring-greedy (jaal/undirected))))
    (is (= {:chromatic-number 0 :colors {}} (prop/coloring-sdl (jaal/undirected))))
    (is (= {:chromatic-number 0 :colors {}} (prop/coloring-dsatur (jaal/undirected))))
    (is (= {:chromatic-number 0 :colors {} :timed-out? false}
           (prop/coloring-exact (jaal/undirected))))
    (let [edgeless (reduce jaal/add-node (jaal/undirected) [1 2 3])
          k4       (complete-graph 4)
          c5       (cycle-graph 5)
          petersen (jaal/from-edges :undirected
                                    [[0 1] [1 2] [2 3] [3 4] [4 0]
                                     [5 7] [7 9] [9 6] [6 8] [8 5]
                                     [0 5] [1 6] [2 7] [3 8] [4 9]])
          loop-g   (jaal/from-edges :undirected [[1 1]])]
      (is (= 1 (:chromatic-number (prop/coloring-exact edgeless))))
      (is (= 4 (:chromatic-number (prop/coloring-exact k4))))
      (is (= 3 (:chromatic-number (prop/coloring-exact c5))))
      (let [rp (prop/coloring-exact petersen)]
        (is (= 3 (:chromatic-number rp)))
        (is (false? (:timed-out? rp)))
        (is (prop/valid-coloring? petersen (:colors rp))))
      (is (prop/valid-coloring? k4 (:colors (prop/coloring-greedy k4))))
      (is (prop/valid-coloring? k4 (:colors (prop/coloring-sdl k4))))
      (is (= 4 (:chromatic-number (prop/coloring-sdl k4))))
      (is (prop/valid-coloring? petersen (:colors (prop/coloring-sdl petersen))))
      (is (prop/valid-coloring? k4 (:colors (prop/coloring-dsatur k4))))
      (is (nil? (prop/coloring-greedy loop-g)))
      (is (nil? (prop/coloring-sdl loop-g)))
      (is (nil? (prop/coloring-dsatur loop-g)))
      (is (nil? (prop/coloring-exact loop-g))))))

;; =============================================================================
;; Tree Decomposition
;; =============================================================================

(deftest tree-decomposition-test
  (testing "empty, tree, cycle, K4, and disconnected graphs with both heuristics"
    (let [empty-td (prop/tree-decomposition (jaal/undirected))
          tree     (jaal/from-edges :undirected [[1 2] [2 3] [2 4] [4 5]])
          c5       (cycle-graph 5)
          k4       (complete-graph 4)
          disc     (jaal/from-edges :undirected [[1 2] [2 3] [10 11]])]
      (is (prop/valid-tree-decomposition? empty-td (jaal/undirected)))
      (is (= 0 (:width empty-td)))
      (doseq [h [:min-degree :min-fill]]
        (is (= 1 (prop/treewidth-upper-bound tree {:heuristic h})))
        (is (= 2 (prop/treewidth-upper-bound c5 {:heuristic h})))
        (is (= 3 (prop/treewidth-upper-bound k4 {:heuristic h})))
        (doseq [g [tree c5 k4 disc]]
          (is (prop/valid-tree-decomposition?
               (prop/tree-decomposition g {:heuristic h})
               g))))))

  (testing "invalid tree decompositions detected by valid? and bad heuristic throws"
    (let [g (jaal/from-edges :undirected [[1 2] [2 3]])
          ;; Missing edge (2,3)
          bad-edge {:bags  {0 #{1 2} 1 #{3}}
                    :tree  (jaal/from-edges :undirected [[0 1]])
                    :width 1}
          ;; Broken running intersection for node 1
          bad-ri   {:bags  {0 #{1 2} 1 #{2 3} 2 #{1 3}}
                    :tree  (jaal/from-edges :undirected [[0 1] [1 2]])
                    :width 1}]
      (is (not (prop/valid-tree-decomposition? bad-edge g)))
      (is (not (prop/valid-tree-decomposition? bad-ri g)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":heuristic"
                            (prop/tree-decomposition g {:heuristic :bogus}))))))

;; =============================================================================
;; Planarity, Combinatorial Embeddings & Kuratowski Witnesses
;; =============================================================================

(deftest planarity-test
  (testing "planar graphs: empty, K4, cube, octahedron, icosahedron, cut-vertex blocks"
    (let [k4          (complete-graph 4)
          cube        (jaal/from-edges :undirected
                                       [[0 1] [1 2] [2 3] [3 0]
                                        [4 5] [5 6] [6 7] [7 4]
                                        [0 4] [1 5] [2 6] [3 7]])
          octahedron  (jaal/from-edges :undirected
                                       [[0 1] [0 2] [0 3] [0 4]
                                        [5 1] [5 2] [5 3] [5 4]
                                        [1 2] [2 3] [3 4] [4 1]])
          icosahedron (jaal/from-edges :undirected
                                       [[0 1] [0 2] [0 3] [0 4] [0 5]
                                        [1 2] [2 3] [3 4] [4 5] [5 1]
                                        [1 6] [2 6] [2 7] [3 7] [3 8]
                                        [4 8] [4 9] [5 9] [5 10] [1 10]
                                        [6 7] [7 8] [8 9] [9 10] [10 6]
                                        [11 6] [11 7] [11 8] [11 9] [11 10]])
          glued       (jaal/from-edges :undirected
                                       [[0 1] [1 2] [2 0]
                                        [2 3]
                                        [3 4] [4 5] [5 6] [6 3] [3 5]])]
      (is (prop/planar? (jaal/undirected)))
      (is (= {} (prop/planar-embedding (jaal/undirected))))
      (is (nil? (prop/kuratowski-witness (jaal/undirected))))
      (doseq [[g expected-faces] [[k4 4] [cube 6] [octahedron 8] [icosahedron 20] [glued 4]]]
        (is (prop/planar? g))
        (is (nil? (prop/kuratowski-witness g)))
        (let [emb   (prop/planar-embedding g)
              faces (prop/embedding-faces emb)]
          (is (some? emb))
          (is (= expected-faces (count faces)))))))

  (testing "non-planar graphs and exact Kuratowski witnesses (K5, K3,3, subdivisions, Petersen)"
    (let [k5       (complete-graph 5)
          k33      (complete-bipartite 3 3)
          ;; Subdivide edge (0,1) of K5 into 0-10-11-1
          sub-k5   (-> k5
                       (jaal/remove-edge 0 1)
                       (jaal/add-edges [[0 10 1] [10 11 1] [11 1 1]]))
          ;; Subdivide edge (0,3) of K3,3 into 0-20-3
          sub-k33  (-> k33
                       (jaal/remove-edge 0 3)
                       (jaal/add-edges [[0 20 1] [20 3 1]]))
          ;; Petersen graph: non-planar with K3,3 subdivision witness!
          petersen (jaal/from-edges :undirected
                                    [[0 1] [1 2] [2 3] [3 4] [4 0]
                                     [5 7] [7 9] [9 6] [6 8] [8 5]
                                     [0 5] [1 6] [2 7] [3 8] [4 9]])]
      (doseq [[g expected-type] [[k5 :k5] [sub-k5 :k5]
                                 [k33 :k33] [sub-k33 :k33]
                                 [petersen :k33]]]
        (is (not (prop/planar? g)))
        (is (nil? (prop/planar-embedding g)))
        (let [w (prop/kuratowski-witness g)]
          (is (some? w))
          (is (= expected-type (:type w)))
          (is (not (prop/planar? (:subgraph w)))))))

    (testing "directed graph returns false / nil"
      (is (not (prop/planar? (jaal/directed))))
      (is (nil? (prop/planar-embedding (jaal/directed))))
      (is (nil? (prop/kuratowski-witness (jaal/directed)))))

    (testing "CSRGraph inputs (dense and non-dense)"
      (let [c-k4 (csr/from-graph (complete-graph 4))
            c-k5 (csr/from-graph (complete-graph 5))
            c-kw (csr/from-edges :undirected [[:a :b] [:b :c] [:c :a]])]
        (is (prop/planar? c-k4))
        (is (= 4 (count (prop/planar-embedding c-k4))))
        (is (nil? (prop/kuratowski-witness c-k4)))
        (is (not (prop/planar? c-k5)))
        (is (nil? (prop/planar-embedding c-k5)))
        (is (= :k5 (:type (prop/kuratowski-witness c-k5))))
        (is (prop/planar? c-kw))
        (is (= 3 (count (prop/planar-embedding c-kw))))))))

;; =============================================================================
;; Weisfeiler-Lehman Structural Hashing
;; =============================================================================

(deftest wl-hash-test
  (testing "isomorphic graphs yield identical 32-char hex hashes; non-isomorphic differ"
    (let [p1  (jaal/from-edges :undirected [[1 2] [2 3] [3 4]])
          p2  (jaal/from-edges :undirected [[:a :b] [:b :c] [:c :d]])
          s4  (jaal/from-edges :undirected [[1 2] [1 3] [1 4]])
          d1  (jaal/from-edges :directed [[1 2] [2 3]])
          d2  (jaal/from-edges :directed [[:x :y] [:y :z]])
          d3  (jaal/from-edges :directed [[1 2] [3 2]])
          h1  (prop/graph-hash p1)
          h2  (prop/graph-hash p2)]
      (is (string? h1))
      (is (= 32 (count h1)))
      (is (= h1 h2))
      (is (prop/wl-isomorphic? p1 p2))
      (is (not (prop/wl-isomorphic? p1 s4)))
      (is (prop/wl-isomorphic? d1 d2))
      (is (not (prop/wl-isomorphic? d1 d3)))
      ;; Custom node-label-fn distinguishes labeled graphs
      (is (not= (prop/graph-hash p1 {:node-label-fn (fn [_ u] (if (= u 1) "A" "B"))})
                (prop/graph-hash p1 {:node-label-fn (fn [_ _] "B")})))
      ;; 0 iterations works; negative iterations throws
      (is (= 32 (count (prop/graph-hash p1 {:iterations 0}))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"iterations"
                            (prop/graph-hash p1 {:iterations -1}))))))

(deftest coloring-and-structure-edge-cases-test
  (testing "coloring edge cases: empty, edgeless, bipartite, directed, self-loops, timeout, invalid maps"
    (let [empty-g (jaal/undirected)
          edgeless (-> (jaal/undirected) (jaal/add-node :a) (jaal/add-node :b))
          dir-tri (-> (jaal/directed) (jaal/add-edge 0 1 1) (jaal/add-edge 1 2 1) (jaal/add-edge 2 0 1))
          looped  (-> (jaal/undirected) (jaal/add-edge :a :a 1))]
      (is (= {:chromatic-number 0 :colors {}} (prop/coloring-greedy empty-g) (prop/coloring-dsatur empty-g)))
      (is (= {:chromatic-number 0 :colors {} :timed-out? false} (prop/coloring-exact empty-g)))
      (is (= 1 (:chromatic-number (prop/coloring-exact edgeless))))
      (is (= 3 (:chromatic-number (prop/coloring-greedy dir-tri))
             (:chromatic-number (prop/coloring-dsatur dir-tri))
             (:chromatic-number (prop/coloring-exact dir-tri))))
      (is (nil? (prop/coloring-greedy looped)))
      (is (nil? (prop/coloring-dsatur looped)))
      (is (nil? (prop/coloring-exact looped)))
      (is (:timed-out? (prop/coloring-exact dir-tri {:timeout-ms -1})))
      (is (not (prop/valid-coloring? dir-tri nil)))
      (is (not (prop/valid-coloring? dir-tri {0 1 1 2})))
      (is (not (prop/valid-coloring? dir-tri {0 1 1 1 2 2})))))

  (testing "structural predicates: empty, directed, self-loops, non-arborescences, chordality"
    (let [empty-u (jaal/undirected)
          empty-d (jaal/directed)
          solo-u  (jaal/add-node empty-u :a)
          loop-u  (jaal/add-edge solo-u :a :a 1)
          dir-k3  (-> empty-d
                      (jaal/add-edge 0 1 1) (jaal/add-edge 1 0 1)
                      (jaal/add-edge 1 2 1) (jaal/add-edge 2 1 1)
                      (jaal/add-edge 0 2 1) (jaal/add-edge 2 0 1))
          two-roots (-> empty-d (jaal/add-node 0) (jaal/add-node 1) (jaal/add-edge 0 2 1) (jaal/add-edge 1 2 1))
          indeg-2   (-> empty-d (jaal/add-edge 0 2 1) (jaal/add-edge 1 2 1))
          disconn-n1 (-> empty-d (jaal/add-node 0) (jaal/add-edge 1 2 1) (jaal/add-edge 2 1 1))]
      (is (prop/strongly-connected? empty-u))
      (is (prop/weakly-connected? empty-u))
      (is (prop/strongly-connected? empty-d))
      (is (prop/weakly-connected? empty-d))
      (is (prop/complete? empty-u))
      (is (prop/complete? solo-u))
      (is (not (prop/complete? loop-u)))
      (is (prop/complete? dir-k3))
      (is (prop/regular? empty-u 3))
      (is (prop/regular? loop-u 2))
      (is (prop/regular? dir-k3 2))
      (is (= 0 (prop/minimum-degree empty-u)))
      (is (= 2 (prop/minimum-degree loop-u)))
      (is (= 4 (prop/minimum-degree dir-k3)))
      (is (nil? (prop/arborescence-root empty-u)))
      (is (nil? (prop/arborescence-root two-roots)))
      (is (nil? (prop/arborescence-root indeg-2)))
      (is (nil? (prop/arborescence-root disconn-n1)))
      (is (= [] (prop/perfect-elimination-ordering empty-u)))
      (is (nil? (prop/perfect-elimination-ordering dir-k3))))))

(ns jaal.transform-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.transform :as tx]))

;; =============================================================================
;; Structure & Direction Conversions
;; =============================================================================

(deftest self-loops-and-direction-test
  (testing "add-self-loops preserves existing loops and adds missing ones"
    (let [g  (-> (jaal/directed)
                 (jaal/add-edge 1 2 10)
                 (jaal/add-edge 1 1 99))
          g' (tx/add-self-loops g 5)]
      (is (= 99 (jaal/edge-data g' 1 1)))
      (is (= 5 (jaal/edge-data g' 2 2)))
      (is (= 10 (jaal/edge-data g' 1 2)))))

  (testing "remove-self-loops removes only loops"
    (let [g  (-> (jaal/undirected)
                 (jaal/add-edge 1 2 10)
                 (jaal/add-edge 1 1 99)
                 (jaal/add-edge 2 2 5))
          g' (tx/remove-self-loops g)]
      (is (not (jaal/has-edge? g' 1 1)))
      (is (not (jaal/has-edge? g' 2 2)))
      (is (jaal/has-edge? g' 1 2))
      (is (= 1 (jaal/edge-count g')))))

  (testing "to-directed and to-undirected"
    (let [u (jaal/from-edges :undirected [[1 2 7]])
          d (tx/to-directed u)]
      (is (jaal/directed? d))
      (is (= 2 (jaal/edge-count d)))
      (is (= 7 (jaal/edge-data d 1 2)))
      (is (= 7 (jaal/edge-data d 2 1))))

    (let [d  (jaal/from-edges :directed [[1 2 10] [2 1 20] [2 3 5]])
          u' (tx/to-undirected d +)]
      (is (jaal/undirected? u'))
      (is (= 30 (jaal/edge-data u' 1 2)))
      (is (= 30 (jaal/edge-data u' 2 1)))
      (is (= 5 (jaal/edge-data u' 2 3)))
      (is (= 5 (jaal/edge-data u' 3 2)))
      (is (= 2 (jaal/edge-count u'))))))

;; =============================================================================
;; Mapping, Updating, Filtering & Relabeling
;; =============================================================================

(deftest map-update-filter-relabel-test
  (let [g (-> (jaal/directed)
              (jaal/add-node :a 1)
              (jaal/add-node :b 2)
              (jaal/add-node :c 3)
              (jaal/add-edges [[:a :b 10] [:b :c 20] [:a :c 5]]))]
    (testing "map-nodes & map-nodes-indexed"
      (let [m1 (tx/map-nodes g #(* 10 %))
            m2 (tx/map-nodes-indexed g (fn [id d] [id d]))]
        (is (= 10 (jaal/node-data m1 :a)))
        (is (= 30 (jaal/node-data m1 :c)))
        (is (= [:b 2] (jaal/node-data m2 :b)))))

    (testing "update-node"
      (let [g' (-> g
                   (tx/update-node :a 0 #(+ % 100))
                   (tx/update-node :d 42 inc))]
        (is (= 101 (jaal/node-data g' :a)))
        (is (= 42 (jaal/node-data g' :d)))))

    (testing "filter-nodes & filter-nodes-indexed prune incident edges"
      (let [f1 (tx/filter-nodes g #(>= % 2))
            f2 (tx/filter-nodes-indexed g (fn [id _] (not= id :b)))]
        (is (= #{:b :c} (set (jaal/nodes f1))))
        (is (= 1 (jaal/edge-count f1)))
        (is (jaal/has-edge? f1 :b :c))
        (is (= #{:a :c} (set (jaal/nodes f2))))
        (is (= 1 (jaal/edge-count f2)))
        (is (jaal/has-edge? f2 :a :c))))

    (testing "map-edges, map-edges-indexed, update-edge, filter-edges"
      (let [me  (tx/map-edges g #(* 2 %))
            mei (tx/map-edges-indexed g (fn [u v w] [u v w]))
            ue  (-> g
                    (tx/update-edge :a :b 0 #(+ % 5))
                    (tx/update-edge :c :a 99 inc)
                    (tx/update-edge :a :missing 99 inc))
            fe  (tx/filter-edges g (fn [_ _ w] (>= w 10)))]
        (is (= 20 (jaal/edge-data me :a :b)))
        (is (= [:a :b 10] (jaal/edge-data mei :a :b)))
        (is (= 15 (jaal/edge-data ue :a :b)))
        (is (= 99 (jaal/edge-data ue :c :a)))
        (is (not (jaal/has-edge? ue :a :missing)))
        (is (= 2 (jaal/edge-count fe)))
        (is (not (jaal/has-edge? fe :a :c)))))

    (testing "relabel-nodes and normalize-node-ids"
      (let [rel  (tx/relabel-nodes g name)
            norm (tx/normalize-node-ids g)]
        (is (= #{"a" "b" "c"} (set (jaal/nodes rel))))
        (is (= 10 (jaal/edge-data rel "a" "b")))
        (is (= #{0 1 2} (set (jaal/nodes norm))))
        (is (= 3 (jaal/edge-count norm)))
        (is (= 10 (jaal/edge-data norm 0 1)))))))

;; =============================================================================
;; Subgraph, Ego Graph, Complement, Contract, Quotient
;; =============================================================================

(deftest subgraph-ego-complement-test
  (let [g (jaal/from-edges :directed [[1 2 1] [2 3 1] [3 4 1] [5 1 1]])]
    (testing "subgraph"
      (let [sub (tx/subgraph g [1 2 3 99])]
        (is (= #{1 2 3} (set (jaal/nodes sub))))
        (is (= 2 (jaal/edge-count sub)))))

    (testing "ego-graph successors vs neighbors"
      (let [e0 (tx/ego-graph g 1 0)
            e1 (tx/ego-graph g 1 1)
            e2 (tx/ego-graph g 1 2)
            en (tx/ego-graph g 1 1 {:mode :neighbors})]
        (is (= #{1} (set (jaal/nodes e0))))
        (is (= #{1 2} (set (jaal/nodes e1))))
        (is (= #{1 2 3} (set (jaal/nodes e2))))
        (is (= #{1 2 5} (set (jaal/nodes en))))
        (is (= 0 (jaal/order (tx/ego-graph g 999 2))))))

    (testing "complement"
      (let [tri (jaal/from-edges :undirected [[1 2] [2 3]])
            c   (tx/complement tri :c)]
        (is (= 1 (jaal/edge-count c)))
        (is (= :c (jaal/edge-data c 1 3)))
        (is (not (jaal/has-edge? c 1 2)))))))

(deftest contract-and-quotient-test
  (testing "contract merges b into a and combines parallel edges"
    (let [g  (jaal/from-edges :undirected [[1 2 5] [1 3 10] [2 3 7] [2 4 3]])
          g' (tx/contract g 1 2 +)]
      (is (= #{1 3 4} (set (jaal/nodes g'))))
      (is (not (jaal/has-node? g' 2)))
      (is (not (jaal/has-edge? g' 1 1)))
      (is (= 17 (jaal/edge-data g' 1 3)))
      (is (= 3 (jaal/edge-data g' 1 4)))
      (is (= 2 (jaal/edge-count g')))))

  (testing "contract on directed graph redirects in and out edges cleanly"
    (let [g  (jaal/from-edges :directed [[0 2 4] [2 3 6] [1 3 5] [1 2 9]])
          g' (tx/contract g 1 2 +)]
      (is (= #{0 1 3} (set (jaal/nodes g'))))
      (is (= 4 (jaal/edge-data g' 0 1)))
      (is (= 11 (jaal/edge-data g' 1 3)))
      (is (not (jaal/has-edge? g' 1 1)))))

  (testing "quotient-graph condenses partition blocks"
    (let [g  (jaal/from-edges :directed [[1 2 1] [2 3 5] [1 3 7] [3 4 2]])
          qg (tx/quotient-graph g {1 :a, 2 :a, 3 :b, 4 :b} {:combine-weight +})]
      (is (= #{:a :b} (set (jaal/nodes qg))))
      (is (= 1 (jaal/edge-count qg)))
      (is (= 12 (jaal/edge-data qg :a :b))))))

;; =============================================================================
;; Transitive Closure & Reduction
;; =============================================================================

(deftest transitive-closure-and-reduction-test
  (testing "DAG closure adds indirect reachability edges"
    (let [dag (jaal/from-edges :directed [[1 2 10] [2 3 20] [3 4 30]])
          tc  (tx/transitive-closure dag 1)]
      (is (= 6 (jaal/edge-count tc)))
      (is (= 10 (jaal/edge-data tc 1 2)))
      (is (= 1 (jaal/edge-data tc 1 3)))
      (is (= 1 (jaal/edge-data tc 1 4)))
      (is (= 1 (jaal/edge-data tc 2 4)))))

  (testing "DAG reduction removes redundant transitive edges"
    (let [dag (jaal/from-edges :directed [[1 2] [2 3] [1 3] [3 4] [1 4]])
          tr  (tx/transitive-reduction dag)]
      (is (= 3 (jaal/edge-count tr)))
      (is (jaal/has-edge? tr 1 2))
      (is (jaal/has-edge? tr 2 3))
      (is (jaal/has-edge? tr 3 4))
      (is (not (jaal/has-edge? tr 1 3)))
      (is (not (jaal/has-edge? tr 1 4)))))

  (testing "cyclic graph: closure works, reduction returns nil"
    (let [cyc (jaal/from-edges :directed [[1 2] [2 3] [3 1]])
          tc  (tx/transitive-closure cyc)]
      (is (jaal/has-edge? tc 1 3))
      (is (jaal/has-edge? tc 2 1))
      (is (jaal/has-edge? tc 3 2))
      (is (nil? (tx/transitive-reduction cyc))))))

;; =============================================================================
;; Set Algebra, Products, Line Graph, Power & Isomorphism
;; =============================================================================

(deftest set-operations-test
  (let [g1 (jaal/from-edges :directed [[1 2 10] [2 3 20]])
        g2 (jaal/from-edges :directed [[2 3 99] [3 4 30]])]
    (testing "union / compose"
      (let [u (tx/union g1 g2)]
        (is (= #{1 2 3 4} (set (jaal/nodes u))))
        (is (= 3 (jaal/edge-count u)))
        (is (= 99 (jaal/edge-data u 2 3)))))

    (testing "intersection"
      (let [i (tx/intersection g1 g2)]
        (is (= #{2 3} (set (jaal/nodes i))))
        (is (= 1 (jaal/edge-count i)))
        (is (= 20 (jaal/edge-data i 2 3)))))

    (testing "difference & symmetric-difference"
      (let [d  (tx/difference g1 g2)
            sd (tx/symmetric-difference g1 g2)]
        (is (= #{1} (set (jaal/nodes d))))
        (is (= 0 (jaal/edge-count d)))
        (is (= #{1 4} (set (jaal/nodes sd))))))

    (testing "disjoint-union preserves all nodes and edges"
      (let [du (tx/disjoint-union g1 g2)]
        (is (= 6 (jaal/order du)))
        (is (= 4 (jaal/edge-count du)))
        (is (jaal/has-edge? du [0 1] [0 2]))
        (is (jaal/has-edge? du [1 3] [1 4]))))

    (testing "mismatched kinds throw"
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"same kind"
                            (tx/union g1 (jaal/undirected)))))))

(deftest products-line-graph-power-test
  (let [p2 (jaal/from-edges :undirected [[0 1 1]])
        p3 (jaal/from-edges :undirected [[0 1 1] [1 2 1]])]
    (testing "cartesian product of P2 and P3 is 2x3 grid (6 nodes, 7 edges)"
      (let [grid (tx/cartesian-product p2 p3)]
        (is (= 6 (jaal/order grid)))
        (is (= 7 (jaal/edge-count grid)))
        (is (jaal/has-edge? grid [0 0] [0 1]))
        (is (jaal/has-edge? grid [0 0] [1 0]))
        (is (not (jaal/has-edge? grid [0 0] [1 1])))))

    (testing "tensor, strong, and lexicographic products"
      (is (= 4 (jaal/edge-count (tx/tensor-product p2 p3))))
      (is (= 11 (jaal/edge-count (tx/strong-product p2 p3))))
      (is (= 13 (jaal/edge-count (tx/lexicographic-product p2 p3)))))

    (testing "line-graph of undirected P3 is P2"
      (let [lg (tx/line-graph p3)]
        (is (= 2 (jaal/order lg)))
        (is (= 1 (jaal/edge-count lg)))
        (is (jaal/has-edge? lg #{0 1} #{1 2}))))

    (testing "power computes exact k-hop distance on original graph"
      (let [p5 (jaal/from-edges :undirected [[0 1] [1 2] [2 3] [3 4]])
            p5-0 (tx/power p5 0)
            p5-1 (tx/power p5 1)
            p5-2 (tx/power p5 2)]
        (is (= 0 (jaal/edge-count p5-0)))
        (is (= p5 p5-1))
        ;; Distance 2 pairs: (0,2), (1,3), (2,4) -> 4 + 3 = 7 edges; (0,3) has dist 3!
        (is (= 7 (jaal/edge-count p5-2)))
        (is (jaal/has-edge? p5-2 0 2))
        (is (not (jaal/has-edge? p5-2 0 3)))))))

(deftest subgraph-and-isomorphic-test
  (testing "subgraph?"
    (let [big   (jaal/from-edges :directed [[1 2] [2 3] [3 4]])
          small (jaal/from-edges :directed [[1 2] [2 3]])
          other (jaal/from-edges :directed [[1 3]])]
      (is (true? (tx/subgraph? small big)))
      (is (false? (tx/subgraph? big small)))
      (is (false? (tx/subgraph? other big)))))

  (testing "isomorphic? distinguishes structures and self-loops"
    (let [g1    (jaal/from-edges :undirected [[1 2] [2 3] [3 1]])
          g2    (jaal/from-edges :undirected [[:a :b] [:b :c] [:c :a]])
          path3 (jaal/from-edges :undirected [[1 2] [2 3] [3 4]])
          loop1 (-> (jaal/from-edges :directed [[1 2]]) (jaal/add-edge 1 1 1))
          loop2 (-> (jaal/from-edges :directed [[1 2]]) (jaal/add-edge 2 2 1))]
      (is (true? (tx/isomorphic? g1 g2)))
      (is (false? (tx/isomorphic? g1 path3)))
      (is (false? (tx/isomorphic? loop1 loop2))))))

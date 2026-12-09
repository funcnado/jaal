(ns jaal.connectivity-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.dag :as dag]
            [jaal.property :as prop]))

;; =============================================================================
;; Connected & Weakly Connected Components
;; =============================================================================

(deftest components-test
  (testing "empty and single-node graphs"
    (is (= [] (conn/connected-components (jaal/undirected))))
    (is (true? (conn/connected? (jaal/undirected))))
    (is (= [[1]] (conn/connected-components (jaal/add-node (jaal/undirected) 1)))))

  (testing "multiple undirected components with isolated node"
    (let [g     (-> (jaal/from-edges :undirected [[1 2] [2 3] [4 5]])
                    (jaal/add-node 6))
          comps (set (map set (conn/connected-components g)))]
      (is (= #{#{1 2 3} #{4 5} #{6}} comps))
      (is (false? (conn/connected? g)))))

  (testing "weakly connected components ignore edge direction"
    (let [g     (jaal/from-edges :directed [[1 2] [3 2] [4 5]])
          comps (set (map set (conn/weakly-connected-components g)))]
      (is (= #{#{1 2 3} #{4 5}} comps)))))

;; =============================================================================
;; Strongly Connected Components (Tarjan & Kosaraju)
;; =============================================================================

(deftest scc-test
  (testing "DAG has all singleton SCCs"
    (let [g (jaal/from-edges :directed [[1 2] [2 3] [1 3]])]
      (is (= #{#{1} #{2} #{3}} (set (map set (conn/tarjan g)))))
      (is (= #{#{1} #{2} #{3}} (set (map set (conn/kosaraju g)))))))

  (testing "graph with multiple SCCs and cross edges"
    (let [g        (jaal/from-edges :directed
                                    [[1 2] [2 3] [3 1]
                                     [3 4]
                                     [4 5] [5 4]
                                     [5 6]])
          expected #{#{1 2 3} #{4 5} #{6}}]
      (is (= expected (set (map set (conn/tarjan g)))))
      (is (= expected (set (map set (conn/kosaraju g)))))))

  (testing "stack-safe on deep 2,000-node cycle"
    (let [n     2000
          edges (conj (mapv (fn [i] [i (inc i)]) (range (dec n))) [(dec n) 0])
          g     (jaal/from-edges :directed edges)
          t-scc (conn/tarjan g)
          k-scc (conn/kosaraju g)]
      (is (= 1 (count t-scc)))
      (is (= n (count (first t-scc))))
      (is (= 1 (count k-scc)))
      (is (= n (count (first k-scc)))))))

;; =============================================================================
;; Bridges & Articulation Points
;; =============================================================================

(deftest bridges-and-articulation-points-test
  (testing "barbell graph (two triangles joined by a bridge)"
    (let [g   (jaal/from-edges :undirected
                               [[1 2] [2 3] [3 1]
                                [3 4]
                                [4 5] [5 6] [6 4]])
          res (conn/bridges-and-articulation-points g)]
      (is (= #{#{3 4}} (set (map set (:bridges res)))))
      (is (= #{3 4} (:articulation-points res)))))

  (testing "cycle has no bridges and no articulation points"
    (let [c4 (jaal/from-edges :undirected [[1 2] [2 3] [3 4] [4 1]])]
      (is (empty? (conn/bridges c4)))
      (is (empty? (conn/articulation-points c4)))))

  (testing "star graph: center is sole AP, all spokes are bridges"
    (let [star (jaal/from-edges :undirected [[0 1] [0 2] [0 3] [0 4]])]
      (is (= 4 (count (conn/bridges star))))
      (is (= #{0} (conn/articulation-points star)))))

  (testing "directed graph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"undirected"
                          (conn/bridges (jaal/directed))))))

;; =============================================================================
;; K-Core Decomposition
;; =============================================================================

(deftest k-core-test
  (testing "empty graph"
    (is (= {} (conn/core-numbers (jaal/undirected))))
    (is (= 0 (conn/degeneracy (jaal/undirected))))
    (is (= {} (conn/shell-decomposition (jaal/undirected)))))

  (testing "triangle with tail and isolated node"
    ;; 1-2-3 is a 2-core triangle; 3-4 is a 1-core tail; 5 is isolated (0-core)
    (let [g (-> (jaal/from-edges :undirected [[1 2] [2 3] [3 1] [3 4]])
                (jaal/add-node 5))]
      (is (= {1 2, 2 2, 3 2, 4 1, 5 0} (conn/core-numbers g)))
      (is (= 2 (conn/degeneracy g)))
      (is (= {0 #{5}, 1 #{4}, 2 #{1 2 3}} (conn/shell-decomposition g)))
      (is (= #{1 2 3} (set (jaal/nodes (conn/k-core g 2)))))
      (is (= #{1 2 3 4} (set (jaal/nodes (conn/k-core g 1)))))
      (is (= #{} (set (jaal/nodes (conn/k-core g 3)))))))

  (testing "directed graph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"undirected"
                          (conn/core-numbers (jaal/directed))))))

;; =============================================================================
;; Exact & HLL Reachability
;; =============================================================================

(deftest reachability-test
  (testing "DAG descendants and ancestors"
    (let [g (jaal/from-edges :directed [[1 2] [2 3] [1 4] [4 3]])]
      (is (= {1 3, 2 1, 4 1, 3 0} (conn/reachability-counts g :descendants)))
      (is (= {1 0, 2 1, 4 1, 3 3} (conn/reachability-counts g :ancestors)))))

  (testing "cyclic graph with SCCs"
    (let [g (jaal/from-edges :directed [[1 2] [2 1] [2 3] [3 4]])]
      (is (= {1 3, 2 3, 3 1, 4 0} (conn/reachability-counts g :descendants)))
      (is (= {1 1, 2 1, 3 2, 4 3} (conn/reachability-counts g :ancestors)))))

  (testing "HLL estimate approximates exact counts closely"
    (let [n     200
          edges (mapv (fn [i] [i (inc i)]) (range (dec n)))
          g     (jaal/from-edges :directed edges)
          est   (conn/reachability-counts-estimate g :descendants)]
      (is (= 0 (get est (dec n))))
      (is (<= (abs (- (get est 0) (dec n))) 25))))

  (testing "invalid direction throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"direction"
                          (conn/reachability-counts (jaal/directed) :sideways)))))

;; =============================================================================
;; SCC Condensation, Biconnected Components & Block-Cut Tree
;; =============================================================================

(deftest condensation-test
  (testing "empty graph"
    (let [{:keys [dag node->scc sccs]} (conn/condensation (jaal/directed))]
      (is (dag/dag? dag))
      (is (= 0 (dag/order dag)))
      (is (= {} node->scc))
      (is (= [] sccs))))

  (testing "collapses cyclic SCCs into a DAG with cross-SCC edges"
    (let [g (jaal/from-edges :directed [[1 2] [2 1] [2 3] [3 4] [4 3] [1 4]])
          {:keys [dag node->scc sccs]} (conn/condensation g)
          s12 (get node->scc 1)
          s34 (get node->scc 3)]
      (is (dag/dag? dag))
      (is (= 2 (count sccs)))
      (is (= 2 (dag/order dag)))
      (is (= s12 (get node->scc 2)))
      (is (= s34 (get node->scc 4)))
      (is (not= s12 s34))
      (is (true? (dag/has-edge? dag s12 s34)))
      (is (= 1 (dag/edge-count dag)))
      (is (= 2 (:size (dag/node-data dag s12))))
      (is (= #{1 2} (set (:nodes (dag/node-data dag s12))))))))

(deftest biconnected-components-and-block-cut-tree-test
  (testing "empty, isolated, and self-loop-only graphs yield no blocks"
    (is (= [] (conn/biconnected-components (jaal/undirected))))
    (is (= [] (conn/biconnected-components (-> (jaal/undirected)
                                               (jaal/add-node 1)
                                               (jaal/add-edge 2 2 1))))))

  (testing "path graph splits into single-edge blocks joined by cut vertices"
    (let [p3     (jaal/from-edges :undirected [[1 2] [2 3]])
          blocks (set (conn/biconnected-components p3))
          bct    (conn/block-cut-tree p3)]
      (is (= #{#{1 2} #{2 3}} blocks))
      (is (= #{2} (:cut-vertices bct)))
      (is (= 3 (jaal/order (:tree bct))))
      (is (= 2 (jaal/edge-count (:tree bct))))
      (is (true? (prop/tree? (:tree bct))))))

  (testing "bowtie graph (two triangles sharing vertex 0)"
    (let [bowtie (jaal/from-edges :undirected [[0 1] [1 2] [2 0]
                                               [0 3] [3 4] [4 0]])
          blocks (set (conn/biconnected-components bowtie))
          {:keys [tree cut-vertices]} (conn/block-cut-tree bowtie)]
      (is (= #{#{0 1 2} #{0 3 4}} blocks))
      (is (= #{0} cut-vertices))
      (is (= 3 (jaal/order tree)))
      (is (= 2 (jaal/edge-count tree)))
      (is (true? (prop/tree? tree)))
      (is (true? (prop/bipartite? tree)))))

  (testing "triangle attached via bridge has two blocks and one cut vertex"
    (let [g   (jaal/from-edges :undirected [[0 1] [1 2] [2 3] [3 1]])
          bct (conn/block-cut-tree g)]
      (is (= #{#{0 1} #{1 2 3}} (set (:blocks bct))))
      (is (= #{1} (:cut-vertices bct)))
      (is (true? (prop/tree? (:tree bct))))))

  (testing "disconnected graph produces a block-cut forest"
    (let [g   (jaal/from-edges :undirected [[1 2] [2 3] [10 11] [11 12] [12 10]])
          bct (conn/block-cut-tree g)]
      (is (= #{#{1 2} #{2 3} #{10 11 12}} (set (:blocks bct))))
      (is (= #{2} (:cut-vertices bct)))
      (is (true? (prop/forest? (:tree bct))))))

  (testing "directed graphs throw"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"undirected"
                          (conn/biconnected-components (jaal/directed))))
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"undirected"
                          (conn/block-cut-tree (jaal/directed))))))

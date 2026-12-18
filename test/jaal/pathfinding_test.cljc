(ns jaal.pathfinding-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.pathfinding :as pf]
            [jaal.pathfinding.impl.a-star :as a-star]
            [jaal.pathfinding.impl.bellman-ford :as bf]
            [jaal.pathfinding.brandes :as brandes]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]
            [jaal.pathfinding.path :as path]))

;; =============================================================================
;; Path Utilities
;; =============================================================================

(deftest path-utilities-test
  (let [p (path/make-path [:a :b :c] 12)]
    (is (not (path/empty-path? p)))
    (is (= 2 (path/path-length p)))
    (is (= :a (path/start p)))
    (is (= :c (path/finish p)))
    (is (= [[:a :b] [:b :c]] (vec (path/edges p))))
    (is (path/contains-node? p :b))
    (is (not (path/contains-node? p :z)))
    (is (= {:nodes [:c :b :a] :weight 12} (path/reverse-path p))))

  (testing "hydrate-path validates edges and sums weights"
    (let [g (jaal/from-edges :directed [[:a :b 4] [:b :c 6]])]
      (is (= {:nodes [:a :b :c] :weight 10} (path/hydrate-path g [:a :b :c])))
      (is (= {:nodes [:a] :weight 0} (path/hydrate-path g [:a])))
      (is (nil? (path/hydrate-path g [:a :c])))
      (is (nil? (path/hydrate-path g [:missing]))))))

;; =============================================================================
;; Dijkstra, A*, Implicit Search & Widest Path
;; =============================================================================

(deftest dijkstra-and-a-star-test
  (let [g (jaal/from-edges :directed
                           [["A" "B" 4] ["A" "C" 2] ["B" "D" 5]
                            ["C" "B" 1] ["C" "D" 8] ["C" "E" 10]
                            ["D" "E" 2] ["D" "F" 6] ["E" "F" 2]])]
    (testing "Dijkstra finds optimal shortest path and all distances"
      (let [p     (pf/dijkstra g "A" "F")
            dists (pf/single-source-distances g "A")]
        (is (= ["A" "C" "B" "D" "E" "F"] (:nodes p)))
        (is (= 12 (:weight p)))
        (is (= {"A" 0 "C" 2 "B" 3 "D" 8 "E" 10 "F" 12} dists))))

    (testing "A* with admissible heuristic matches Dijkstra"
      (let [p (pf/a-star g "A" "F" (fn [_ _] 0))]
        (is (= 12 (:weight p)))
        (is (= "A" (first (:nodes p))))
        (is (= "F" (peek (:nodes p))))))

    (testing "same source and target, unreachable, and missing endpoints"
      (is (= {:nodes ["A"] :weight 0} (pf/dijkstra g "A" "A")))
      (is (nil? (pf/dijkstra g "F" "A")))
      (is (nil? (pf/dijkstra g "A" "MISSING")))
      (is (= {} (pf/single-source-distances g "MISSING")))))

  (testing "A* and Dijkstra on implicit 2D weighted grid with :key-fn"
    (let [walls #{[1 0] [1 1]}
          succs (fn [[x y]]
                  (for [[dx dy] [[1 0] [-1 0] [0 1] [0 -1]]
                        :let [nx (+ x dx) ny (+ y dy)]
                        :when (and (<= 0 nx 2) (<= 0 ny 2) (not (contains? walls [nx ny])))]
                    [[nx ny] 1]))
          h     (fn [[x y]] (+ (abs (- 2 x)) (abs (- 0 y))))
          pa    (a-star/implicit-shortest-path [0 0] succs #(= % [2 0]) h)
          pd    (dijkstra/implicit-shortest-path [0 0] succs #(= % [2 0]))]
      (is (= 6 (:weight pa)))
      (is (= 6 (:weight pd)))))

  (testing "widest-path maximizes bottleneck edge capacity"
    (let [g (jaal/from-edges :directed
                             [[:a :b 10] [:b :d 2]
                              [:a :c 5]  [:c :d 6]])
          p (pf/widest-path g :a :d)]
      (is (= [:a :c :d] (:nodes p)))
      (is (= 5 (:weight p)))
      (is (= {:nodes [:a] :weight nil} (pf/widest-path g :a :a)))
      (is (nil? (pf/widest-path g :d :a))))))

;; =============================================================================
;; Bidirectional BFS & Dijkstra
;; =============================================================================

(deftest bidirectional-test
  (let [g (jaal/from-edges :directed
                           [[1 2 4] [1 3 2] [2 4 5] [3 2 1]
                            [3 4 8] [4 5 2] [5 6 2]])]
    (testing "bidirectional BFS finds shortest hop path"
      (let [p (pf/bidirectional-bfs g 1 6)]
        (is (= 1 (first (:nodes p))))
        (is (= 6 (peek (:nodes p))))
        (is (= 4 (:weight p)))
        (is (nil? (pf/bidirectional-bfs g 6 1)))))

    (testing "bidirectional Dijkstra matches standard Dijkstra"
      (let [pd (pf/dijkstra g 1 6)
            pb (pf/bidirectional-dijkstra g 1 6)]
        (is (= (:weight pd) (:weight pb)))
        (is (= 12 (:weight pb)))
        (is (nil? (pf/bidirectional-dijkstra g 6 1)))))))

;; =============================================================================
;; Bellman-Ford, Floyd-Warshall, Johnson & Distance Matrix
;; =============================================================================

(deftest negative-weights-and-all-pairs-test
  (testing "Bellman-Ford handles negative weights without negative cycles"
    (let [g (jaal/from-edges :directed
                             [[:a :b 4] [:a :c 5] [:c :b -3] [:b :d 2]])
          p (pf/bellman-ford g :a :d)]
      (is (= [:a :c :b :d] (:nodes p)))
      (is (= 4 (:weight p)))
      (is (false? (pf/negative-cycle? g :a)))))

  (testing "Implicit Bellman-Ford handles negative weights, :key-fn, unreachable, and negative cycles"
    (let [adj   {:a [[:b 4] [:c 5]]
                 :c [[:b -3]]
                 :b [[:d 2]]
                 :d []}
          p     (bf/implicit-shortest-path :a #(get adj % []) #(= % :d))
          p-key (bf/implicit-shortest-path
                 {:id :a :tag 0}
                 (fn [{:keys [id tag]}]
                   (map (fn [[nxt w]] [{:id nxt :tag (inc tag)} w]) (get adj id [])))
                 #(= (:id %) :d)
                 {:key-fn :id})
          cyc   {1 [[2 1]] 2 [[3 -5]] 3 [[1 1]]}]
      (is (= {:nodes [:a :c :b :d] :weight 4} p))
      (is (= 4 (:weight p-key)))
      (is (= [:a :c :b :d] (mapv :id (:nodes p-key))))
      (is (nil? (bf/implicit-shortest-path :d #(get adj % []) #(= % :a))))
      (is (= :negative-cycle
             (bf/implicit-shortest-path 1 #(get cyc % []) #(= % 99) {:max-iterations 10})))))

  (testing "Bellman-Ford, Floyd-Warshall, and Johnson detect negative cycles and extract witnesses"
    (let [cyc      (jaal/from-edges :directed [[1 2 1] [2 3 -5] [3 1 1]])
          tail-cyc (jaal/from-edges :directed [[0 1 10] [1 2 1] [2 3 -5] [3 1 1] [9 10 1]])
          loop-g   (jaal/from-edges :directed [[1 1 -2]])
          no-neg   (jaal/from-edges :directed [[:a :b 4] [:a :c 5] [:c :b -3] [:b :d 2]])]
      (is (= :negative-cycle (pf/bellman-ford cyc 1 3)))
      (is (= :negative-cycle (bf/single-source-distances cyc 1)))
      (is (true? (pf/negative-cycle? cyc 1)))
      (is (= :negative-cycle (pf/floyd-warshall cyc)))
      (is (= :negative-cycle (pf/johnson cyc)))
      (is (= :negative-cycle (pf/distance-matrix cyc [1 2 3])))
      ;; Witness extraction: whole-graph, from-source, tail, self-loop, and nil cases
      (let [w1 (pf/negative-cycle cyc)
            w2 (pf/negative-cycle tail-cyc 0)
            w3 (pf/negative-cycle loop-g)]
        (is (= -3 (:weight w1)))
        (is (= (first (:nodes w1)) (peek (:nodes w1))))
        (is (= #{1 2 3} (set (:nodes w1))))
        (is (= -3 (:weight w2)))
        (is (= #{1 2 3} (set (:nodes w2))))
        (is (= {:nodes [1 1] :weight -2} w3)))
      (is (nil? (pf/negative-cycle tail-cyc 9)))
      (is (some? (pf/negative-cycle tail-cyc)))
      (is (nil? (pf/negative-cycle no-neg)))
      (is (nil? (pf/negative-cycle (jaal/directed))))))

  (testing "Floyd-Warshall, Johnson, and Distance Matrix agree on negative-edge DAG"
    (let [g  (jaal/from-edges :directed [[:a :b 4] [:a :c 5] [:c :b -3] [:b :d 2]])
          fw (pf/floyd-warshall g)
          jn (pf/johnson g)
          dm (pf/distance-matrix g [:a :d])]
      (is (= fw jn))
      (is (= 4 (get fw [:a :d])))
      (is (= 2 (get fw [:a :b])))
      (is (= {[:a :a] 0 [:a :d] 4 [:d :d] 0} dm))))

  (testing "Unweighted SSSP and all-pairs"
    (let [g  (jaal/from-edges :directed [[1 2] [2 3] [1 3] [3 4]])
          sp (pf/shortest-path-unweighted g 1 4)
          ap (pf/all-pairs-unweighted g)]
      (is (= {:nodes [1 3 4] :weight 2} sp))
      (is (= 2 (get-in ap [1 4])))
      (is (= 0 (get-in ap [1 1])))
      (is (nil? (get-in ap [4 1]))))))

;; =============================================================================
;; Yen's K-Shortest, Suurballe, Brandes, LCA & Chinese Postman
;; =============================================================================

(deftest yen-k-shortest-paths-test
  (let [g     (jaal/from-edges :directed
                               [[:c :d 3] [:c :e 2] [:e :d 1] [:e :f 2]
                                [:e :g 3] [:d :f 4] [:f :g 2] [:f :h 1]
                                [:g :h 2]])
        paths (pf/k-shortest-paths g :c :h 3)]
    (is (= 3 (count paths)))
    (is (= [5 7 8] (mapv :weight paths)))
    (is (= [:c :e :f :h] (:nodes (first paths))))
    (is (= [] (pf/k-shortest-paths g :h :c 3)))))

(deftest suurballe-disjoint-paths-test
  (testing "finds two optimal edge-disjoint paths requiring cancellation"
    ;; Classic Suurballe trap: greedy P1 = 1->2->3->4 (cost 3) blocks everything,
    ;; whereas Suurballe cancels 2->3 and finds 1->2->4 + 1->3->4 (total cost 6).
    (let [g     (jaal/from-edges :directed
                                 [[1 2 1] [2 3 1] [3 4 1]
                                  [1 3 2] [2 4 2]])
          paths (pf/suurballe g 1 4)]
      (is (= 2 (count paths)))
      (is (= 6 (reduce + (map :weight paths))))
      (is (= #{[1 2 4] [1 3 4]} (set (map :nodes paths))))))

  (testing "returns nil when fewer than 2 disjoint paths exist"
    (let [bridge (jaal/from-edges :directed [[1 2 1] [2 3 1] [3 4 1]])]
      (is (nil? (pf/suurballe bridge 1 4))))))

(deftest brandes-discovery-and-accumulation-test
  (testing "diamond graph has 2 shortest paths from :a to :d"
    (let [g    (jaal/from-edges :undirected [[:a :b 1] [:a :c 1] [:b :d 1] [:c :d 1]])
          disc (brandes/discovery g :a)
          nd   (brandes/accumulate-node-dependencies disc)
          ed   (brandes/accumulate-edge-dependencies disc false)]
      (is (= 2 (get-in disc [:sigmas :d])))
      (is (= 1 (get-in disc [:sigmas :b])))
      (is (= 0.5 (get nd :b)))
      (is (= 0.5 (get nd :c)))
      (is (= 1.5 (get ed #{:a :b})))
      (is (= 0.5 (get ed #{:b :d}))))))

(deftest lca-binary-lifting-test
  (let [tree  (jaal/from-edges :undirected
                               [[1 2] [1 3] [2 4] [2 5] [3 6] [5 7]])
        state (pf/lca-preprocess tree 1)]
    (is (some? state))
    (is (= 2 (pf/lca state 4 5)))
    (is (= 2 (pf/lca state 4 7)))
    (is (= 1 (pf/lca state 7 6)))
    (is (= 2 (pf/lca state 2 7)))
    (is (= 3 (pf/tree-distance state 4 7)))
    (is (= 5 (pf/tree-distance state 7 6)))
    (is (= 0 (pf/tree-distance state 5 5)))
    (is (nil? (pf/lca state 1 :missing))))

  (testing "preprocess returns nil for cyclic or disconnected graphs"
    (is (nil? (pf/lca-preprocess (jaal/from-edges :undirected [[1 2] [2 3] [3 1]]) 1)))
    (is (nil? (pf/lca-preprocess (-> (jaal/from-edges :undirected [[1 2]]) (jaal/add-node 3)) 1)))
    (is (nil? (pf/lca-preprocess (jaal/undirected) 1)))))

(deftest chinese-postman-test
  (testing "Eulerian cycle traverses every edge once"
    (let [c4  (jaal/from-edges :undirected [[1 2 2] [2 3 3] [3 4 4] [4 1 5]])
          res (pf/chinese-postman c4)]
      (is (= 14 (:weight res)))
      (is (= (first (:nodes res)) (peek (:nodes res))))
      (is (= 5 (count (:nodes res))))))

  (testing "non-Eulerian path duplicates shortest matching between odd vertices"
    (let [p3  (jaal/from-edges :undirected [[1 2 3] [2 3 5]])
          res (pf/chinese-postman p3)]
      ;; Must go 1->2->3->2->1: total weight 2 * (3 + 5) = 16
      (is (= 16 (:weight res)))
      (is (= (first (:nodes res)) (peek (:nodes res))))))

  (testing "returns nil on directed, empty, or disconnected graphs"
    (is (nil? (pf/chinese-postman (jaal/from-edges :directed [[1 2 1] [2 1 1]]))))
    (is (nil? (pf/chinese-postman (jaal/undirected))))
    (is (nil? (pf/chinese-postman (jaal/from-edges :undirected [[1 2 1] [3 4 1]]))))))

(deftest all-shortest-paths-test
  (testing "diamond with two tied shortest paths and one longer path"
    (let [g     (jaal/from-edges :directed [[:a :b 2] [:b :d 3]
                                            [:a :c 1] [:c :d 4]
                                            [:a :d 7]])
          paths (pf/all-shortest-paths g :a :d)]
      (is (= 2 (count paths)))
      (is (= #{[:a :b :d] [:a :c :d]} (set (map :nodes paths))))
      (is (every? #(= 5 (:weight %)) paths))))

  (testing "3x3 grid has 6 shortest paths from corner to corner"
    (let [edges (for [r (range 3)
                      c (range 3)
                      [dr dc] [[0 1] [1 0]]
                      :let [nr (+ r dr) nc (+ c dc)]
                      :when (and (< nr 3) (< nc 3))]
                  [[r c] [nr nc] 1])
          g     (jaal/from-edges :directed edges)
          paths (pf/all-shortest-paths g [0 0] [2 2])]
      (is (= 6 (count paths)))
      (is (every? #(= 4 (:weight %)) paths))))

  (testing "edge cases, :max-paths cap, zero-weight cycle safety, and custom semiring"
    (let [g (jaal/from-edges :directed [[:a :b 2] [:b :d 3] [:a :c 1] [:c :d 4]])]
      (is (= [{:nodes [:a] :weight 0}] (pf/all-shortest-paths g :a :a)))
      (is (= [] (pf/all-shortest-paths g :d :a)))
      (is (= [] (pf/all-shortest-paths g :missing :d)))
      (is (= [] (pf/all-shortest-paths g :a :d {:max-paths 0})))
      (is (= 1 (count (pf/all-shortest-paths g :a :d {:max-paths 1}))))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (pf/all-shortest-paths g :a :d {:max-paths -1}))))
    ;; Zero-weight cycle must still terminate with loopless paths
    (let [z (jaal/from-edges :directed [[:a :b 0] [:b :a 0] [:b :c 1]])]
      (is (= [{:nodes [:a :b :c] :weight 1}] (pf/all-shortest-paths z :a :c))))
    ;; Max-product semiring
    (let [links (jaal/from-edges :directed [[:a :b 0.5] [:b :d 0.8]
                                            [:a :c 0.8] [:c :d 0.5]
                                            [:a :d 0.3]])
          paths (pf/all-shortest-paths links :a :d {:zero 1.0 :add * :compare #(compare %2 %1)})]
      (is (= #{[:a :b :d] [:a :c :d]} (set (map :nodes paths)))))))

(deftest all-simple-paths-test
  (testing "K4 has 5 simple paths between any two distinct vertices"
    (let [k4 (jaal/from-edges :undirected [[0 1] [0 2] [0 3] [1 2] [1 3] [2 3]])]
      (is (= #{[0 3]
               [0 1 3] [0 2 3]
               [0 1 2 3] [0 2 1 3]}
             (set (pf/all-simple-paths k4 0 3))))
      (is (= [] (pf/all-simple-paths k4 0 3 {:max-depth 0})))
      (is (= [[0 3]] (pf/all-simple-paths k4 0 3 {:max-depth 1})))
      (is (= #{[0 3] [0 1 3] [0 2 3]}
             (set (pf/all-simple-paths k4 0 3 {:max-depth 2}))))
      (is (= 2 (count (pf/all-simple-paths k4 0 3 {:max-paths 2}))))
      (is (= [] (pf/all-simple-paths k4 0 3 {:max-paths 0})))))

  (testing "trivial, unreachable, missing, and invalid option cases"
    (let [g (jaal/from-edges :directed [[1 2] [2 1] [3 4]])]
      (is (= [[1]] (pf/all-simple-paths g 1 1)))
      (is (= [[1]] (pf/all-simple-paths g 1 1 {:max-depth 0})))
      (is (= [[1 2]] (pf/all-simple-paths g 1 2)))
      (is (= [] (pf/all-simple-paths g 1 4)))
      (is (= [] (pf/all-simple-paths g 99 1)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (pf/all-simple-paths g 1 2 {:max-depth -1})))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (pf/all-simple-paths g 1 2 {:max-paths -1}))))))

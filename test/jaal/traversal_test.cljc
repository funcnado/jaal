(ns jaal.traversal-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.traversal :as t]))

;; =============================================================================
;; BFS & DFS
;; =============================================================================

(deftest bfs-test
  (testing "linear path"
    (let [g (jaal/from-edges :directed [[1 2] [2 3]])]
      (is (= [1 2 3] (t/bfs g 1)))
      (is (= [1 2 3] (t/walk g 1 :breadth-first)))))

  (testing "tree visits level by level"
    (let [g      (jaal/from-edges :directed [[1 2] [1 3] [2 4] [2 5]])
          result (t/bfs g 1)]
      (is (= 1 (first result)))
      (is (= #{2 3} (set (subvec result 1 3))))
      (is (= #{4 5} (set (subvec result 3 5))))))

  (testing "cycle terminates without revisiting"
    (let [g (jaal/from-edges :directed [[1 2] [2 3] [3 1]])]
      (is (= [1 2 3] (t/bfs g 1)))))

  (testing "isolated and nonexistent start nodes"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "Isolated")
                (jaal/add-node 2 "Other"))]
      (is (= [1] (t/bfs g 1)))
      (is (= [] (t/bfs g 99)))))

  (testing "undirected graph"
    (let [g      (jaal/from-edges :undirected [[1 2] [2 3]])
          result (t/bfs g 2)]
      (is (= 2 (first result)))
      (is (= #{1 3} (set (rest result)))))))

(deftest dfs-test
  (testing "linear path, cycle, diamond, and isolated"
    (is (= [1 2 3] (t/dfs (jaal/from-edges :directed [[1 2] [2 3]]) 1)))
    (is (= [1 2 3] (t/dfs (jaal/from-edges :directed [[1 2] [2 3] [3 1]]) 1)))
    (let [diamond (jaal/from-edges :directed [[1 2] [1 3] [2 4] [3 4]])
          res     (t/dfs diamond 1)]
      (is (= 1 (first res)))
      (is (= 4 (count res)))
      (is (= #{1 2 3 4} (set res))))
    (is (= [] (t/dfs (jaal/directed) :missing)))))

;; =============================================================================
;; Best-First & Random Discovery
;; =============================================================================

(deftest best-first-and-random-test
  (testing "best-first visits lowest edge weight first"
    (let [g (jaal/from-edges :directed [[1 2 10] [1 3 5] [3 4 1]])]
      (is (= [1 3 4 2] (t/best-first g 1 (fn [_node weight _meta] weight))))))

  (testing "best-first can prioritize highest edge weight first"
    (let [g (jaal/from-edges :directed [[1 2 10] [1 3 5]])]
      (is (= [1 2 3] (t/best-first g 1 (fn [_node weight _meta] (- weight)))))))

  (testing "random order visits all reachable nodes once"
    (let [g   (jaal/from-edges :undirected [[1 2] [2 3] [3 4] [4 5] [1 5]])
          res (t/walk g 1 :random)]
      (is (= 1 (first res)))
      (is (= 5 (count res)))
      (is (= #{1 2 3 4 5} (set res))))))

;; =============================================================================
;; walk-until & fold-walk
;; =============================================================================

(deftest walk-until-and-fold-walk-test
  (let [g (jaal/from-edges :directed [[1 2] [2 3] [3 4]])]
    (testing "walk-until stops inclusively at target"
      (is (= [1 2 3] (t/walk-until g 1 :bfs #(= % 3))))
      (is (= [1 2 3] (t/walk-until g 1 :dfs #(= % 3))))
      (is (= [1 2 3 4] (t/walk-until g 1 :bfs #(= % 99)))))

    (testing "fold-walk with :stop limits depth"
      (let [nearby (t/fold-walk g 1 []
                                (fn [acc node {:keys [depth]}]
                                  (if (< depth 2)
                                    [:continue (conj acc node)]
                                    [:stop (conj acc node)])))]
        (is (= [1 2 3] nearby))))

    (testing "fold-walk returns initial for missing start node"
      (is (= :untouched
             (t/fold-walk g 999 :untouched (fn [acc _ _] [:continue (conj acc :bad)])))))))

;; =============================================================================
;; find-path & reachable?
;; =============================================================================

(deftest find-path-and-reachable-test
  (testing "shortest unweighted path chosen over longer route"
    (let [g (jaal/from-edges :directed [[1 2] [2 3] [3 4] [1 4]])]
      (is (= [1 4] (t/find-path g 1 4)))
      (is (true? (t/reachable? g 1 4)))))

  (testing "multi-hop path and unreachable reverse direction"
    (let [g (jaal/from-edges :directed [[1 2] [2 3]])]
      (is (= [1 2 3] (t/find-path g 1 3)))
      (is (true? (t/reachable? g 1 3)))
      (is (nil? (t/find-path g 3 1)))
      (is (false? (t/reachable? g 3 1)))))

  (testing "same node, missing nodes, and false node ID"
    (let [g (-> (jaal/directed)
                (jaal/add-node false "F")
                (jaal/add-node :b "B")
                (jaal/add-edge false :b 1))]
      (is (= [false] (t/find-path g false false)))
      (is (= [false :b] (t/find-path g false :b)))
      (is (nil? (t/find-path g false :missing)))
      (is (nil? (t/find-path g :missing :b)))
      (is (nil? (t/find-path g :missing :missing)))
      (is (false? (t/reachable? g :missing :missing))))))

;; =============================================================================
;; random-walk & re-exported topological sorts
;; =============================================================================

(deftest random-walk-and-toposort-reexports-test
  (testing "random-walk takes requested steps on cycle"
    (let [g    (jaal/from-edges :directed [[1 2] [2 1]])
          path (t/random-walk g 1 4)]
      (is (= [1 2 1 2 1] path))))

  (testing "random-walk stops early at dead-end, handles <=0 and missing start"
    (let [g (jaal/from-edges :directed [[1 2]])]
      (is (= [1 2] (t/random-walk g 1 10)))
      (is (= [1] (t/random-walk g 1 0)))
      (is (= [1] (t/random-walk g 1 -3)))
      (is (= [] (t/random-walk g 99 5))))
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"steps must be an integer"
                          (t/random-walk (jaal/directed) 1 :three))))

  (testing "random-walk and :random traversal are deterministic with :seed"
    (let [g (jaal/from-edges :undirected [[1 2] [2 3] [3 4] [4 5] [5 1] [1 3] [2 4]])]
      (is (= (t/random-walk g 1 15 {:seed 77})
             (t/random-walk g 1 15 {:seed 77})))
      (is (= (t/walk g 1 :random {:seed 77})
             (t/walk g 1 :random {:seed 77})))))

  (testing "topological-sort re-exports"
    (let [g (jaal/from-edges :directed [[2 3] [1 3]])]
      (is (= 3 (count (t/topological-sort g))))
      (is (= [1 2 3] (t/lexicographical-topological-sort g))))))

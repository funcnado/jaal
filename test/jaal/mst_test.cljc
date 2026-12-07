(ns jaal.mst-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.mst :as mst]))

;; =============================================================================
;; Undirected MST: Kruskal, Prim, Boruvka & Maximum Spanning Tree
;; =============================================================================

(deftest undirected-mst-algorithms-test
  (testing "empty and single-node undirected graphs"
    (doseq [f [mst/kruskal mst/prim mst/boruvka mst/maximum-spanning-tree mst/uniform-spanning-tree]]
      (let [r0 (f (jaal/undirected))
            r1 (f (jaal/add-node (jaal/undirected) :only))]
        (is (= [] (:edges r0)))
        (is (= 0 (:total-weight r0)))
        (is (= [] (:edges r1)))
        (is (= 0 (:total-weight r1))))))

  (testing "classic weighted graph: Kruskal, Prim, and Boruvka match optimal weight"
    (let [g (jaal/from-edges :undirected
                             [[1 2 4] [1 3 1] [2 3 2] [2 4 5] [3 4 8] [3 5 10] [4 5 2]])
          k (mst/kruskal g)
          p (mst/prim g {:from 1})
          b (mst/boruvka g)]
      ;; Optimal MST: (1,3)=1, (2,3)=2, (2,4)=5, (4,5)=2 => total 10
      (is (= 4 (count (:edges k)) (count (:edges p)) (count (:edges b))))
      (is (= 10 (:total-weight k) (:total-weight p) (:total-weight b)))))

  (testing "maximum spanning tree picks heaviest acyclic edges"
    (let [g (jaal/from-edges :undirected [[1 2 4] [1 3 1] [2 3 2] [2 4 5] [3 4 8]])
          m (mst/maximum-spanning-tree g)]
      ;; Max ST: (3,4)=8, (2,4)=5, (1,2)=4 => total 17
      (is (= 3 (count (:edges m))))
      (is (= 17 (:total-weight m)))))

  (testing "disconnected graph yields minimum spanning forest"
    (let [g (jaal/from-edges :undirected [[1 2 3] [2 3 1] [1 3 5] [10 11 4]])
          k (mst/kruskal g)
          p (mst/prim g)
          b (mst/boruvka g)]
      (is (= 3 (count (:edges k)) (count (:edges p)) (count (:edges b))))
      (is (= 8 (:total-weight k) (:total-weight p) (:total-weight b)))))

  (testing "equal-weight ties do not introduce cycles in Boruvka"
    (let [g (jaal/from-edges :undirected [[1 2 1] [2 3 1] [3 4 1] [4 1 1] [1 3 1]])
          b (mst/boruvka g)]
      (is (= 3 (count (:edges b))))
      (is (= 3 (:total-weight b)))))

  (testing "directed graph throws on undirected MST algorithms"
    (doseq [f [mst/kruskal mst/prim mst/boruvka mst/maximum-spanning-tree mst/uniform-spanning-tree]]
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"undirected"
                            (f (jaal/directed)))))))

;; =============================================================================
;; Chu-Liu / Edmonds' Minimum Spanning Arborescence
;; =============================================================================

(deftest edmonds-minimum-arborescence-test
  (testing "simple acyclic directed graph"
    (let [g   (jaal/from-edges :directed [[1 2 10] [1 3 20] [2 3 5]])
          res (mst/minimum-arborescence g 1)]
      (is (= 15 (:total-weight res)))
      (is (= 1 (:root res)))
      (is (= 2 (count (:edges res))))))

  (testing "requires cycle contraction (classic Edmonds case)"
    ;; Cheapest incoming for 2,3,4 form a cycle 2->3->4->2 (weights 1,1,1),
    ;; while root 1 enters 2 at cost 10, 3 at cost 5, 4 at cost 8.
    ;; Best MSA enters 3 from 1 (5), then 3->4 (1), 4->2 (1) => total 7!
    (let [g   (jaal/from-edges :directed
                               [[1 2 10] [1 3 5] [1 4 8]
                                [2 3 1] [3 4 1] [4 2 1]])
          res (mst/minimum-arborescence g 1)]
      (is (= 7 (:total-weight res)))
      (is (= 3 (count (:edges res))))
      (is (= #{[1 3] [3 4] [4 2]}
             (set (map (juxt :from :to) (:edges res)))))))

  (testing "returns nil when unreachable node or disconnected cycle exists"
    (let [unreach   (jaal/from-edges :directed [[1 2 1] [3 2 1]])
          disc-cyc  (jaal/from-edges :directed [[1 2 1] [3 4 1] [4 3 1]])]
      (is (nil? (mst/minimum-arborescence unreach 1)))
      (is (nil? (mst/minimum-arborescence disc-cyc 1)))
      (is (nil? (mst/minimum-arborescence unreach :missing)))))

  (testing "undirected graph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"directed"
                          (mst/minimum-arborescence (jaal/undirected) 1)))))

;; =============================================================================
;; Wilson's Uniform Spanning Tree
;; =============================================================================

(deftest wilson-uniform-spanning-tree-test
  (testing "samples valid spanning tree on K4 (including with self-loop)"
    (let [g   (jaal/from-edges :undirected
                               [[1 2 1] [1 3 1] [1 4 1]
                                [2 3 1] [2 4 1] [3 4 1]
                                [1 1 9]])
          res (mst/uniform-spanning-tree g {:root 1})]
      (is (= 3 (count (:edges res))))
      (is (= 3 (:total-weight res)))))

  (testing "deterministic when :seed is provided"
    (let [g  (jaal/from-edges :undirected
                              [[1 2 1] [1 3 1] [1 4 1]
                               [2 3 1] [2 4 1] [3 4 1]])
          r1 (mst/uniform-spanning-tree g {:root 1 :seed 42})
          r2 (mst/uniform-spanning-tree g {:root 1 :seed 42})]
      (is (= r1 r2)))))

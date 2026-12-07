(ns jaal.traversal.sort-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.traversal.sort :as sort]))

(deftest topological-sort-test
  (testing "empty directed graph returns empty vector"
    (is (= [] (sort/topological-sort (jaal/directed)))))

  (testing "single node"
    (let [g (jaal/add-node (jaal/directed) :a)]
      (is (= [:a] (sort/topological-sort g)))))

  (testing "linear chain"
    (let [g (jaal/from-edges :directed [[1 2] [2 3] [3 4]])]
      (is (= [1 2 3 4] (sort/topological-sort g)))))

  (testing "diamond DAG respects all dependencies"
    (let [g     (jaal/from-edges :directed [[:a :b] [:a :c] [:b :d] [:c :d] [:d :e]])
          order (sort/topological-sort g)
          pos   (zipmap order (range))]
      (is (= 5 (count order)))
      (is (= :a (first order)))
      (is (= :e (last order)))
      (is (< (pos :a) (pos :b)))
      (is (< (pos :a) (pos :c)))
      (is (< (pos :b) (pos :d)))
      (is (< (pos :c) (pos :d)))))

  (testing "disconnected components"
    (let [g     (-> (jaal/from-edges :directed [[1 2] [3 4]])
                    (jaal/add-node 5))
          order (sort/topological-sort g)
          pos   (zipmap order (range))]
      (is (= #{1 2 3 4 5} (set order)))
      (is (< (pos 1) (pos 2)))
      (is (< (pos 3) (pos 4)))))

  (testing "cycles return nil"
    (is (nil? (sort/topological-sort (jaal/from-edges :directed [[1 1]]))))
    (is (nil? (sort/topological-sort (jaal/from-edges :directed [[1 2] [2 1]]))))
    (is (nil? (sort/topological-sort (jaal/from-edges :directed [[1 2] [2 3] [3 1]]))))
    (is (nil? (sort/topological-sort (jaal/from-edges :directed [[0 1] [2 3] [3 2]])))))

  (testing "undirected graph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"expects a directed graph"
                          (sort/topological-sort (jaal/undirected))))))

(deftest lexicographical-topological-sort-test
  (testing "empty directed graph returns empty vector"
    (is (= [] (sort/lexicographical-topological-sort (jaal/directed)))))

  (testing "sorts deterministically by node data using default compare"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "c")
                (jaal/add-node 2 "a")
                (jaal/add-node 3 "b")
                (jaal/add-edges [[1 3] [2 3]]))]
      (is (= [2 1 3] (sort/lexicographical-topological-sort g)))))

  (testing "breaks ties by node ID when node data are equal or nil"
    (let [g1 (-> (jaal/directed)
                 (jaal/add-node 10 "same")
                 (jaal/add-node 2 "same")
                 (jaal/add-node 5 "same")
                 (jaal/add-edges [[10 1] [2 1] [5 1]]))
          g2 (jaal/from-edges :directed [[5 1] [3 1] [4 2]])]
      (is (= [2 5 10 1] (sort/lexicographical-topological-sort g1)))
      (is (= [3 4 2 5 1] (sort/lexicographical-topological-sort g2)))))

  (testing "custom 3-way comparator (descending order)"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "a")
                (jaal/add-node 2 "c")
                (jaal/add-node 3 "b")
                (jaal/add-edges [[1 3] [2 3]]))]
      (is (= [2 1 3] (sort/lexicographical-topological-sort g #(compare %2 %1))))))

  (testing "cycles return nil"
    (is (nil? (sort/lexicographical-topological-sort
               (jaal/from-edges :directed [[1 2] [2 3] [3 1]])))))

  (testing "validation errors"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"expects a directed graph"
                          (sort/lexicographical-topological-sort (jaal/undirected))))
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"comparator"
                          (sort/lexicographical-topological-sort (jaal/directed) 123)))))

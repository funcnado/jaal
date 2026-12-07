(ns jaal.multi-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.multi :as multi]))

(deftest multigraph-model-crud-and-collapse-test
  (testing "construction, predicates, parallel edges, and sequential edge IDs"
    (let [mg0        (multi/directed)
          [mg1 e0]   (multi/add-edge mg0 :a :b 10)
          [mg2 e1]   (multi/add-edge mg1 :a :b 3)
          [mg3 e2]   (multi/add-edge mg2 :a :b 7)
          mg4        (multi/add-node mg3 :a "alpha")]
      (is (multi/multigraph? mg4))
      (is (multi/directed? mg4))
      (is (not (multi/undirected? mg4)))
      (is (= [0 1 2] [e0 e1 e2]))
      (is (= "alpha" (multi/node-data mg4 :a)))
      (is (= 2 (multi/order mg4) (multi/node-count mg4)))
      (is (= 3 (multi/edge-count mg4)))
      (is (= 3 (multi/edge-count mg4 :a :b)))
      (is (= 0 (multi/edge-count mg4 :b :a)))
      (is (multi/has-edge? mg4 e1))
      (is (multi/has-edge-between? mg4 :a :b))
      (is (= {:id 1 :from :a :to :b :data 3} (multi/edge mg4 e1)))
      (is (= 3 (multi/edge-data mg4 e1)))
      (is (= [0 1 2] (mapv :id (multi/all-edges mg4))))
      ;; Collapse variants
      (is (= 10 (jaal/edge-data (multi/to-graph mg4) :a :b)))
      (is (= 3 (jaal/edge-data (multi/to-graph-min mg4) :a :b)))
      (is (= 10 (jaal/edge-data (multi/to-graph-max mg4) :a :b)))
      (is (= 20 (jaal/edge-data (multi/to-graph-sum mg4) :a :b)))
      (is (= 210 (jaal/edge-data (multi/to-graph-sum mg4 *) :a :b)))
      ;; Removing one edge preserves sibling parallel edges
      (let [mg5 (multi/remove-edge mg4 e1)]
        (is (not (multi/has-edge? mg5 e1)))
        (is (= 2 (multi/edge-count mg5 :a :b)))
        (is (= [0 2] (mapv :id (multi/edges-between mg5 :a :b)))))
      ;; Removing node removes all incident edges
      (let [mg6 (multi/remove-node mg4 :b)]
        (is (= 1 (multi/order mg6)))
        (is (= 0 (multi/edge-count mg6))))))

  (testing "undirected multigraph degrees with parallel edges and self-loops"
    (let [mg (multi/from-edges :undirected [[:a :b 1] [:a :b 2] [:a :a 5]])]
      (is (multi/undirected? mg))
      ;; :a has 2 edges to :b + 1 self-loop (counts as 2) => degree 4
      (is (= 4 (multi/degree mg :a) (multi/out-degree mg :a) (multi/in-degree mg :a)))
      (is (= 2 (multi/degree mg :b)))
      (is (= 2 (multi/edge-count mg :a :b) (multi/edge-count mg :b :a)))))

  (testing "invalid graph kind or non-multigraph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                          #"Invalid graph kind"
                          (multi/new-graph :mixed)))
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                          #"MultiGraph"
                          (multi/order (jaal/directed))))))

(deftest multigraph-traversal-test
  (testing "bfs, dfs, and edge-ID-aware fold-walk on parallel edges"
    (let [mg (multi/from-edges :directed
                               [[:a :b :fast]
                                [:a :b :scenic]
                                [:b :c :road]
                                [:a :d :rail]])]
      (is (= [:a :b :d :c] (multi/bfs mg :a)))
      (is (= [:a :b :c :d] (multi/dfs mg :a)))
      (is (= [] (multi/bfs mg :missing)))
      (is (= [] (multi/dfs mg :missing)))
      ;; fold-walk delivers BOTH parallel edges (:fast and :scenic) with distinct edge-ids
      (let [seen (multi/fold-walk
                  mg :a []
                  (fn [acc u meta]
                    [:continue (conj acc [u (:edge-id meta) (:edge-data meta)])]))]
        (is (= #{[:a nil nil] [:b 0 :fast] [:b 1 :scenic] [:d 3 :rail] [:c 2 :road]}
               (set seen))))
      ;; :stop prunes successors; :halt aborts immediately
      (let [stopped (multi/fold-walk
                     mg :a []
                     (fn [acc u _]
                       [(if (= u :b) :stop :continue) (conj acc u)]))
            halted  (multi/fold-walk
                     mg :a []
                     (fn [acc u _]
                       [(if (= u :b) :halt :continue) (conj acc u)]))]
        (is (not (some #{:c} stopped)))
        (is (= [:a :b] halted)))
      ;; DFS fold-walk & error validation
      (is (= 5 (count (multi/fold-walk mg :a [] (fn [a u _] [:continue (conj a u)]) {:order :dfs}))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"Unknown traversal"
                            (multi/fold-walk mg :a [] (fn [a _ _] [:continue a]) {:order :bogus}))))))

(deftest multigraph-eulerian-test
  (testing "Seven Bridges of Konigsberg has no Eulerian path; adding 1 bridge creates one"
    (let [konigsberg (multi/from-edges :undirected
                                       [[:north :island 1] [:north :island 2]
                                        [:south :island 3] [:south :island 4]
                                        [:north :east 5]
                                        [:south :east 6]
                                        [:island :east 7]])
          [with-8th _] (multi/add-edge konigsberg :north :south 8)]
      (is (not (multi/has-eulerian-circuit? konigsberg)))
      (is (not (multi/has-eulerian-path? konigsberg)))
      (is (nil? (multi/eulerian-path konigsberg)))
      (is (not (multi/has-eulerian-circuit? with-8th)))
      (is (multi/has-eulerian-path? with-8th))
      (let [trail (multi/eulerian-path with-8th)]
        (is (= 8 (count trail)))
        (is (= (set (multi/edge-ids with-8th)) (set trail))))))

  (testing "parallel-edge Eulerian circuits (undirected & directed) and empty/edgeless"
    (let [u2   (-> (multi/from-edges :undirected [[:a :b 1] [:a :b 2]])
                   (multi/add-node :iso))
          d2   (multi/from-edges :directed [[:a :b 1] [:b :a 2] [:a :b 3] [:b :a 4]])]
      (is (multi/has-eulerian-circuit? u2))
      (is (= #{0 1} (set (multi/eulerian-circuit u2))))
      (is (multi/has-eulerian-circuit? d2))
      (is (= #{0 1 2 3} (set (multi/eulerian-circuit d2))))
      (is (not (multi/has-eulerian-circuit? (multi/undirected))))
      (is (not (multi/has-eulerian-path? (multi/add-node (multi/directed) :a)))))))

(deftest multigraph-cycle-and-toposort-test
  (testing "undirected parallel edges form a 2-cycle; directed parallel edges do not"
    (let [u-par (multi/from-edges :undirected [[:a :b 1] [:a :b 2]])
          d-par (multi/from-edges :directed [[:a :b 1] [:a :b 2] [:b :c 3]])
          d-cyc (multi/from-edges :directed [[:a :b 1] [:b :a 2]])]
      (is (multi/cyclic? u-par))
      (is (not (multi/acyclic? u-par)))
      (is (multi/acyclic? d-par))
      (is (= [:a :b :c] (multi/topological-sort d-par)))
      (is (multi/cyclic? d-cyc))
      (is (nil? (multi/topological-sort d-cyc)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"directed"
                            (multi/topological-sort u-par))))))

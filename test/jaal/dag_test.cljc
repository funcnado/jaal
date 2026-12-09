(ns jaal.dag-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.dag :as dag]))

(deftest dag-model-construction-and-acyclicity-test
  (testing "new-dag, from-graph, from-edges, and to-graph roundtrip"
    (let [d0 (dag/new-dag)]
      (is (dag/dag? d0))
      (is (not (dag/dag? (jaal/directed))))
      (is (= 0 (dag/order d0)))
      (is (= 0 (dag/edge-count d0))))
    (let [g  (jaal/from-edges :directed [[:a :b 2] [:b :c 3]])
          d1 (dag/from-graph g)
          d2 (dag/from-edges [[:a :b 2] [:b :c 3]])]
      (is (dag/dag? d1))
      (is (= g (dag/to-graph d1)))
      (is (= 3 (dag/order d2)))
      (is (= 2 (dag/edge-count d2)))
      (is (= 2 (dag/edge-data d2 :a :b)))
      (is (dag/has-node? d2 :a))
      (is (dag/has-edge? d2 :a :b))))

  (testing "rejects cycles, self-loops, and undirected graphs"
    (let [cyc   (jaal/from-edges :directed [[1 2] [2 3] [3 1]])
          undir (jaal/from-edges :undirected [[1 2]])]
      (is (nil? (dag/from-graph cyc)))
      (is (nil? (dag/from-graph undir)))
      (is (nil? (dag/from-edges [[1 2] [2 1]])))
      (is (nil? (dag/from-edges [[1 1]])))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"cycles"
                            (dag/from-graph! cyc)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"undirected"
                            (dag/from-graph! undir)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"cycles"
                            (dag/from-edges! [[1 2] [2 1]])))))

  (testing "add-node, remove-node, remove-edge, add-edge, add-edges"
    (let [d (-> (dag/new-dag)
                (dag/add-node :a "start")
                (dag/add-edge! :a :b 5)
                (dag/add-edges! [[:b :c 2] [:a :c 10]]))]
      (is (= "start" (dag/node-data d :a)))
      (is (= 2 (dag/out-degree d :a)))
      (is (= 2 (dag/in-degree d :c)))
      (is (= #{:b :c} (set (dag/successor-ids d :a))))
      (is (= #{:a :b} (set (dag/predecessor-ids d :c))))
      (is (nil? (dag/add-edge d :c :a 1)))
      (is (nil? (dag/add-edge d :a :a 1)))
      (is (nil? (dag/add-edges d [[:c :d 1] [:d :a 1]])))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"Cycle detected"
                            (dag/add-edge! d :c :a 1)))
      (let [d' (-> d (dag/remove-edge :a :c) (dag/remove-node :b))]
        (is (= 2 (dag/order d')))
        (is (= 0 (dag/edge-count d')))))))

(deftest dag-algorithms-test
  (testing "empty DAG"
    (let [d (dag/new-dag)]
      (is (= [] (dag/topological-sort d)))
      (is (= [] (dag/topological-generations d)))
      (is (= {:nodes [] :weight 0} (dag/longest-path d)))
      (is (= [] (dag/sources d)))
      (is (= [] (dag/sinks d)))
      (is (= 0 (dag/path-count d :a :b)))
      (is (= #{} (dag/lowest-common-ancestors d :a :b)))))

  (testing "topological generations, critical path, shortest path (with negative weights)"
    (let [d (dag/from-edges! [[:a :b 3] [:a :c 10] [:b :d 4] [:c :d 2] [:b :e -5] [:e :d 1]])]
      ;; Generations: [:a], [:b :c], [:e], [:d]
      (let [gens (dag/topological-generations d)]
        (is (= 4 (count gens)))
        (is (= #{:a} (set (nth gens 0))))
        (is (= #{:b :c} (set (nth gens 1))))
        (is (= #{:e} (set (nth gens 2))))
        (is (= #{:d} (set (nth gens 3)))))
      ;; Critical path: :a -> :c -> :d = 12
      (is (= {:nodes [:a :c :d] :weight 12} (dag/longest-path d)))
      (is (= {:nodes [:a :c :d] :weight 12} (dag/longest-path d :a :d)))
      (is (nil? (dag/longest-path d :d :a)))
      ;; Shortest path with negative edge: :a -> :b -> :e -> :d = 3 - 5 + 1 = -1
      (is (= {:nodes [:a :b :e :d] :weight -1} (dag/shortest-path d :a :d)))
      (is (nil? (dag/shortest-path d :d :a)))
      (is (= {:a 0 :b 3 :c 10 :e -2 :d -1} (dag/single-source-distances d :a)))
      (is (= {} (dag/single-source-distances d :missing)))))

  (testing "sources, sinks, ancestors, descendants, path-count, and multiple LCAs"
    ;; Double-diamond: :r -> :x, :r -> :y, :x -> :a, :x -> :b, :y -> :a, :y -> :b
    ;; Both :x and :y are incomparable LCAs of :a and :b (while :r is strictly above them!)
    (let [d (dag/from-edges! [[:r :x] [:r :y]
                              [:x :a] [:x :b]
                              [:y :a] [:y :b]
                              [:a :t] [:b :t]])]
      (is (= [:r] (dag/sources d)))
      (is (= [:t] (dag/sinks d)))
      (is (= #{:r :x :y :a} (dag/ancestors d :a)))
      (is (= #{:x :a :b :t} (dag/descendants d :x)))
      (is (= #{} (dag/ancestors d :missing)))
      (is (= #{} (dag/descendants d :missing)))
      (is (= 4 (dag/path-count d :r :t)))
      (is (= 1 (dag/path-count d :a :a)))
      (is (= 0 (dag/path-count d :t :r)))
      (is (= #{:x :y} (dag/lowest-common-ancestors d :a :b)))
      (is (= #{:r} (dag/lowest-common-ancestors d :x :y)))
      (is (= #{:x} (dag/lowest-common-ancestors d :x :a)))
      (is (= #{} (dag/lowest-common-ancestors d :a :missing))))))

(deftest dag-semiring-paths-test
  (testing "lexicographic multi-criteria weights on shortest-path, longest-path, and distances"
    (let [d    (dag/from-edges! [[:a :b {:ms 10 :hops 1}]
                                 [:b :c {:ms 15 :hops 1}]
                                 [:a :c {:ms 25 :hops 1}]
                                 [:c :d {:ms 5 :hops 1}]])
          opts {:zero    {:ms 0 :hops 0}
                :add     (fn [x y] {:ms (+ (:ms x) (:ms y))
                                    :hops (+ (:hops x) (:hops y))})
                :compare (fn [x y] (compare [(:ms x) (:hops x)]
                                            [(:ms y) (:hops y)]))}]
      ;; Both :a->:c and :a->:b->:c have 25ms, so :a->:c wins on fewer hops (1 vs 2)
      (is (= {:nodes [:a :c :d] :weight {:ms 30 :hops 2}}
             (dag/shortest-path d :a :d opts)))
      ;; Longest path prefers more hops on the 25ms tie
      (is (= {:nodes [:a :b :c :d] :weight {:ms 30 :hops 3}}
             (dag/longest-path d :a :d opts)))
      (is (= {:nodes [:a :b :c :d] :weight {:ms 30 :hops 3}}
             (dag/longest-path d opts)))
      (is (= {:ms 25 :hops 1}
             (get (dag/single-source-distances d :a opts) :c)))))

  (testing "max-product reliability semiring and empty DAG with custom :zero"
    (let [d    (dag/from-edges! [[:a :b 0.9] [:b :c 0.9] [:a :c 0.75]])
          opts {:zero 1.0 :add * :compare #(compare %2 %1)}]
      (is (= [:a :b :c] (:nodes (dag/shortest-path d :a :c opts))))
      (is (< (abs (- 0.81 (:weight (dag/shortest-path d :a :c opts)))) 1e-9))
      (is (= {:nodes [] :weight {:ms 0}}
             (dag/longest-path (dag/new-dag) {:zero {:ms 0}}))))))

(deftest dag-transitive-closure-and-reduction-test
  (testing "transitive-closure and transitive-reduction preserve DAG type and reachability"
    (let [d   (dag/from-edges! [[:a :b] [:b :c] [:c :d] [:a :c] [:a :d]])
          tr  (dag/transitive-reduction d)
          tc  (dag/transitive-closure d)]
      (is (dag/dag? tr))
      (is (dag/dag? tc))
      ;; Reduction removes redundant shortcuts :a->:c and :a->:d
      (is (= 3 (dag/edge-count tr)))
      (is (false? (dag/has-edge? tr :a :c)))
      (is (false? (dag/has-edge? tr :a :d)))
      ;; Closure adds :b->:d
      (is (= 6 (dag/edge-count tc)))
      (is (true? (dag/has-edge? tc :b :d)))
      ;; Reachability is identical across d, tr, and tc
      (doseq [u (dag/nodes d)]
        (is (= (dag/descendants d u) (dag/descendants tr u) (dag/descendants tc u)))))))

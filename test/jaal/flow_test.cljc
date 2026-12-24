(ns jaal.flow-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.flow :as flow]))

(defn- cut-crossing-capacity
  "Computes the sum of capacities of original edges crossing from `source-side`
   to `sink-side`."
  [g source-side sink-side]
  (reduce (fn [acc u]
            (reduce-kv (fn [a v cap]
                         (if (and (contains? sink-side v) (not= u v) (pos? cap))
                           (+ a cap)
                           a))
                       acc
                       (get-in g [:out-edges u] {})))
          0
          source-side))

;; =============================================================================
;; Maximum Flow: Edmonds-Karp, Dinic, Push-Relabel & extract-min-cut
;; =============================================================================

(deftest max-flow-algorithms-test
  (testing "classic CLRS 6-node network (expected max-flow = 23)"
    (let [g (jaal/from-edges :directed
                             [[:s :v1 16] [:s :v2 13]
                              [:v1 :v2 10] [:v2 :v1 4]
                              [:v1 :v3 12] [:v3 :v2 9]
                              [:v2 :v4 14] [:v4 :v3 7]
                              [:v3 :t 20] [:v4 :t 4]])]
      (doseq [[algo f] [[:edmonds-karp flow/edmonds-karp]
                        [:dinic flow/dinic]
                        [:push-relabel flow/push-relabel]]]
        (let [res (f g :s :t)
              cut (flow/extract-min-cut res)]
          (is (= 23 (:max-flow res)))
          (is (= algo (:algorithm res)))
          (is (= :s (:source res)))
          (is (= :t (:sink res)))
          (is (= 23 (:cut-value cut)))
          (is (contains? (:source-side cut) :s))
          (is (contains? (:sink-side cut) :t))
          (is (= (set (jaal/nodes g)) (into (:source-side cut) (:sink-side cut))))
          (is (= 23 (cut-crossing-capacity g (:source-side cut) (:sink-side cut))))))
      ;; Unified entry point defaults to :dinic and supports explicit :algorithm
      (is (= 23 (:max-flow (flow/max-flow g :s :t))))
      (is (= :dinic (:algorithm (flow/max-flow g :s :t))))
      (is (= 23 (:max-flow (flow/max-flow g :s :t {:algorithm :edmonds-karp}))))
      (is (= 23 (:max-flow (flow/max-flow g :s :t {:algorithm :push-relabel}))))))

  (testing "undirected network max-flow"
    (let [g (jaal/from-edges :undirected
                             [[1 2 5] [1 3 4] [2 3 2] [2 4 3] [3 4 6]])]
      (is (= 9 (:max-flow (flow/edmonds-karp g 1 4))))
      (is (= 9 (:max-flow (flow/dinic g 1 4))))
      (is (= 9 (:max-flow (flow/push-relabel g 1 4))))))

  (testing "edge cases: source == sink, missing nodes, disconnected, zero/negative caps, self-loops"
    (let [g (-> (jaal/from-edges :directed [[1 2 10] [1 1 99] [2 3 0] [3 4 -5]])
                (jaal/add-node 5))]
      (doseq [f [flow/edmonds-karp flow/dinic flow/push-relabel]]
        (is (= 0 (:max-flow (f g 1 1))))
        (is (= 0 (:max-flow (f g 1 :missing))))
        (is (= 0 (:max-flow (f g :missing 2))))
        (is (= 0 (:max-flow (f g 1 5))))
        (is (= 0 (:max-flow (f g 1 3))))
        (is (= 10 (:max-flow (f g 1 2)))))))

  (testing "custom floating-point weight algebra"
    (let [g (jaal/from-edges :directed [[:s :a 1.5] [:s :b 2.25] [:a :t 1.0] [:b :t 2.5]])
          opts {:zero 0.0 :add + :subtract - :compare compare}]
      (doseq [algo [:edmonds-karp :dinic :push-relabel]]
        (is (= 3.25 (:max-flow (flow/max-flow g :s :t (assoc opts :algorithm algo))))))))

  (testing "unknown :algorithm throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                          #"Unknown max-flow algorithm"
                          (flow/max-flow (jaal/directed) :s :t {:algorithm :bogus})))))

;; =============================================================================
;; Minimum Cut: s-t-min-cut, Stoer-Wagner, Karger-Stein, Gomory-Hu Tree
;; =============================================================================

(deftest min-cut-algorithms-test
  (testing "s-t-min-cut matches max-flow on directed network"
    (let [g   (jaal/from-edges :directed [[:s :a 3] [:s :b 2] [:a :t 2] [:b :t 3] [:a :b 1]])
          cut (flow/s-t-min-cut g :s :t)]
      (is (= 5 (:cut-value cut)))
      (is (contains? (:source-side cut) :s))
      (is (contains? (:sink-side cut) :t))))

  (testing "Stoer-Wagner on barbell graph finds the weak bridge"
    (let [g   (jaal/from-edges :undirected
                               [[1 2 10] [2 3 10] [1 3 10]
                                [4 5 10] [5 6 10] [4 6 10]
                                [3 4 2]])
          cut (flow/stoer-wagner g)]
      (is (= 2 (:cut-value cut)))
      (is (= #{#{1 2 3} #{4 5 6}}
             #{(:source-side cut) (:sink-side cut)}))))

  (testing "Stoer-Wagner on K4, disconnected, and trivial graphs"
    (let [k4   (jaal/from-edges :undirected
                                [[1 2 1] [1 3 1] [1 4 1] [2 3 1] [2 4 1] [3 4 1]])
          disc (jaal/from-edges :undirected [[1 2 5] [3 4 5]])
          one  (jaal/add-node (jaal/undirected) :a)]
      (is (= 3 (:cut-value (flow/stoer-wagner k4))))
      (let [dc (flow/stoer-wagner disc)]
        (is (= 0 (:cut-value dc)))
        (is (seq (:source-side dc)))
        (is (seq (:sink-side dc))))
      (is (= {:cut-value 0 :source-side #{} :sink-side #{}}
             (flow/stoer-wagner (jaal/undirected))))
      (is (= {:cut-value 0 :source-side #{:a} :sink-side #{}}
             (flow/stoer-wagner one)))))

  (testing "Karger-Stein on barbell graph, disconnected, trivial, and deterministic :seed"
    (let [barbell (jaal/from-edges :undirected
                                   [[1 2 10] [2 3 10] [1 3 10]
                                    [4 5 10] [5 6 10] [4 6 10]
                                    [3 4 2]])
          r1      (flow/karger-stein barbell {:seed 42 :trials 12})
          r2      (flow/karger-stein barbell {:seed 42 :trials 12})
          disc    (jaal/from-edges :undirected [[1 2 5] [3 4 5]])]
      (is (= r1 r2))
      (is (= 2 (:cut-value r1)))
      (is (= 0 (:cut-value (flow/karger-stein disc {:seed 7}))))
      (is (= {:cut-value 0 :source-side #{} :sink-side #{}}
             (flow/karger-stein (jaal/undirected))))))

  (testing "Gomory-Hu tree & min-cut-query match exact s-t-min-cut for all pairs"
    (let [g     (jaal/from-edges :undirected
                                 [[1 2 1] [1 3 7] [2 3 1]
                                  [2 4 3] [2 5 2] [3 5 4]
                                  [4 5 1] [4 6 6] [5 6 2]])
          tree  (flow/gomory-hu-tree g)
          nodes (vec (jaal/nodes g))]
      (is (= (dec (count nodes)) (jaal/edge-count tree)))
      (doseq [u nodes
              v nodes
              :when (not= u v)]
        (is (= (:cut-value (flow/s-t-min-cut g u v))
               (flow/min-cut-query tree u v))))
      ;; Self and missing queries return nil
      (is (nil? (flow/min-cut-query tree 1 1)))
      (is (nil? (flow/min-cut-query tree 1 :missing)))
      ;; Trivial graphs
      (is (= 0 (jaal/edge-count (flow/gomory-hu-tree (jaal/undirected)))))
      (is (= 0 (jaal/edge-count (flow/gomory-hu-tree (jaal/add-node (jaal/undirected) :x)))))))

  (testing "undirected-only min-cut algorithms throw on directed graphs"
    (doseq [f [flow/stoer-wagner flow/karger-stein flow/gomory-hu-tree]]
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"undirected"
                            (f (jaal/directed)))))))

;; =============================================================================
;; Minimum-Cost Flow: Successive Shortest Path & Network Simplex
;; =============================================================================

(deftest min-cost-flow-test
  (testing "warehouse-to-store network (1-arity numeric demands and map demands)"
    (let [g (-> (jaal/directed)
                (jaal/add-node :w1 -10)
                (jaal/add-node :w2 -5)
                (jaal/add-node :hub 0)
                (jaal/add-node :s1 8)
                (jaal/add-node :s2 7)
                (jaal/add-edge :w1 :hub {:capacity 10 :cost 2})
                (jaal/add-edge :w1 :s1 {:capacity 6 :cost 1})
                (jaal/add-edge :w2 :hub {:capacity 5 :cost 1})
                (jaal/add-edge :hub :s1 {:capacity 5 :cost 2})
                (jaal/add-edge :hub :s2 {:capacity 10 :cost 3})
                (jaal/add-edge :w2 :s2 {:capacity 3 :cost 5}))
          ;; Optimal: w1->s1 (6 @ 1 = 6), w1->hub (4 @ 2 = 8), w2->hub (5 @ 1 = 5),
          ;; hub->s1 (2 @ 2 = 4), hub->s2 (7 @ 3 = 21) => total = 44
          ssp (flow/successive-shortest-path g)
          nsx (flow/network-simplex g)]
      (is (= 44 (:cost ssp) (:cost nsx)))
      (is (= 6 (get-in ssp [:flows [:w1 :s1]])))
      ;; Also works with map node data {:demand ...}
      (let [g-map (-> (jaal/directed)
                      (jaal/add-node :a {:demand -4})
                      (jaal/add-node :b {:demand 4})
                      (jaal/add-edge :a :b {:capacity 5 :cost 3}))]
        (is (= {:cost 12 :flows {[:a :b] 4}}
               (flow/successive-shortest-path g-map)
               (flow/network-simplex g-map))))))

  (testing "4-arity custom extractors"
    (let [g (-> (jaal/directed)
                (jaal/add-node :src {:bal -3})
                (jaal/add-node :dst {:bal 3})
                (jaal/add-edge :src :dst [10 4]))]
      (is (= {:cost 12 :flows {[:src :dst] 3}}
             (flow/successive-shortest-path g :bal first second)
             (flow/network-simplex g :bal first second)))))

  (testing "acyclic negative-cost edges"
    (let [g (-> (jaal/directed)
                (jaal/add-node :s -4)
                (jaal/add-node :m 0)
                (jaal/add-node :t 4)
                (jaal/add-edge :s :m {:capacity 3 :cost -5})
                (jaal/add-edge :m :t {:capacity 3 :cost 2})
                (jaal/add-edge :s :t {:capacity 5 :cost 1}))
          ;; Send 3 via s->m->t (cost -3 each = -9) and 1 via s->t (cost 1) => -8
          ssp (flow/successive-shortest-path g)
          nsx (flow/network-simplex g)]
      (is (= -8 (:cost ssp) (:cost nsx)))))

  (testing "zero supply, unbalanced demands, and infeasible capacity"
    (let [zero-g (-> (jaal/directed)
                     (jaal/add-node :a 0)
                     (jaal/add-node :b 0)
                     (jaal/add-edge :a :b {:capacity 5 :cost 1}))
          unbal  (-> (jaal/directed)
                     (jaal/add-node :a -5)
                     (jaal/add-node :b 3)
                     (jaal/add-edge :a :b {:capacity 10 :cost 1}))
          infeas (-> (jaal/directed)
                     (jaal/add-node :a -5)
                     (jaal/add-node :b 5)
                     (jaal/add-edge :a :b {:capacity 3 :cost 1}))]
      (is (= {:cost 0 :flows {}}
             (flow/successive-shortest-path zero-g)
             (flow/network-simplex zero-g)))
      (is (nil? (flow/successive-shortest-path unbal)))
      (is (nil? (flow/network-simplex unbal)))
      (is (nil? (flow/successive-shortest-path infeas)))
      (is (nil? (flow/network-simplex infeas)))))

  (testing "negative-cost cycle detected by successive-shortest-path and solved by network-simplex"
    (let [g    (-> (jaal/directed)
                   (jaal/add-node :a -1)
                   (jaal/add-node :b 1)
                   (jaal/add-edge :a :b {:capacity 2 :cost -2})
                   (jaal/add-edge :b :a {:capacity 2 :cost -2}))
          circ (-> (jaal/directed)
                   (jaal/add-node :a 0)
                   (jaal/add-node :b 0)
                   (jaal/add-edge :a :b {:capacity 3 :cost -2})
                   (jaal/add-edge :b :a {:capacity 2 :cost 1}))]
      (is (= :negative-cycle (flow/successive-shortest-path g)))
      (is (= :negative-cycle (flow/successive-shortest-path circ)))
      ;; Zero-demand negative-cost circulation: send 2 around a->b->a for total cost -2
      (is (= {:cost -2 :flows {[:a :b] 2 [:b :a] 2}}
             (flow/network-simplex circ)))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (flow/karger-stein (jaal/from-edges :undirected [[0 1 1]]) {:trials 0})))))

  (testing "undirected graph throws"
    (doseq [f [flow/successive-shortest-path flow/network-simplex]]
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"directed"
                            (f (jaal/undirected)))))))

(deftest max-flow-edge-and-generic-algebra-test
  (testing "Dinic generic algebraic fallback (custom ops & JVM rationals) matches Edmonds-Karp and Push-Relabel"
    (let [g    (-> (jaal/directed)
                   (jaal/add-edge :s :a 10.0)
                   (jaal/add-edge :s :b 5.0)
                   (jaal/add-edge :a :b 4.0)
                   (jaal/add-edge :a :t 6.0)
                   (jaal/add-edge :b :t 9.0)
                   (jaal/add-edge :a :a 99.0)
                   (jaal/add-edge :b :a 0.0))
          opts {:zero     0.0
                :add      (fn [a b] (+ a b))
                :subtract (fn [a b] (- a b))
                :compare  (fn [a b] (compare a b))}
          r-di (flow/dinic g :s :t opts)
          r-ek (flow/edmonds-karp g :s :t opts)
          r-pr (flow/push-relabel g :s :t opts)]
      (is (== 15.0 (:max-flow r-di) (:max-flow r-ek) (:max-flow r-pr)))
      (is (= 15.0 (:cut-value (flow/extract-min-cut r-di)))))
    #?(:clj
       (let [g-rat (-> (jaal/directed)
                       (jaal/add-edge :s :a 1/2)
                       (jaal/add-edge :a :t 1/3)
                       (jaal/add-edge :s :t 1/4))]
         (is (= 7/12 (:max-flow (flow/dinic g-rat :s :t))))
         (is (= 7/12 (:max-flow (flow/edmonds-karp g-rat :s :t))))
         (is (= 7/12 (:max-flow (flow/push-relabel g-rat :s :t)))))))

  (testing "max-flow dispatch, degenerate source/sink, and error handling"
    (let [g (-> (jaal/directed)
                (jaal/add-edge :s :t 7))]
      (doseq [algo [:dinic :edmonds-karp :push-relabel]]
        (is (= 7 (:max-flow (flow/max-flow g :s :t {:algorithm algo}))))
        (is (= 0 (:max-flow (flow/max-flow g :s :s {:algorithm algo}))))
        (is (= 0 (:max-flow (flow/max-flow g :missing :t {:algorithm algo}))))
        (is (= 0 (:max-flow (flow/max-flow g :s :missing {:algorithm algo})))))
      (is (= {:cut-value 0 :source-side #{} :sink-side #{:s :t}}
             (flow/extract-min-cut (flow/dinic g :missing :t))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"Unknown max-flow algorithm"
                            (flow/max-flow g :s :t {:algorithm :bogus}))))))

(deftest dinic-deep-chain-and-generic-algebra-test
  (testing "very long chain does not overflow the stack (array Dinic, map and CSR graphs)"
    (let [n     100000
          edges (mapv (fn [i] [i (inc i) 5]) (range n))
          g     (jaal/from-edges :directed edges)]
      (is (= 5 (:max-flow (flow/dinic g 0 n))))))
  (testing "generic (custom algebra) Dinic agrees with the numeric fast path"
    (let [g (jaal/from-edges :directed
                             [[:s :v1 16] [:s :v2 13]
                              [:v1 :v2 10] [:v2 :v1 4]
                              [:v1 :v3 12] [:v3 :v2 9]
                              [:v2 :v4 14] [:v4 :v3 7]
                              [:v3 :t 20] [:v4 :t 4]])
          add' (fn [a b] (+ a b))]
      (is (= 23 (:max-flow (flow/dinic g :s :t {:add add'}))))
      (is (= (:max-flow (flow/dinic g :s :t))
             (:max-flow (flow/dinic g :s :t {:add add'})))))))

(ns jaal.matching-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.matching :as matching]))

(defn- valid-matching?
  [g {:keys [matching pairs size]}]
  (and (= size (count pairs))
       (= (* 2 size) (count matching))
       (every? (fn [[u v]]
                 (and (not= u v)
                      (jaal/has-edge? g u v)
                      (= v (get matching u))
                      (= u (get matching v))))
               pairs)
       (= (* 2 size) (count (into #{} cat pairs)))))

;; =============================================================================
;; Hopcroft-Karp: Maximum Bipartite Matching
;; =============================================================================

(deftest hopcroft-karp-test
  (testing "empty and single-node bipartite graphs"
    (is (= {:matching {} :pairs [] :size 0}
           (matching/hopcroft-karp (jaal/undirected))))
    (is (= {:matching {} :pairs [] :size 0}
           (matching/hopcroft-karp (jaal/add-node (jaal/undirected) :a)))))

  (testing "balanced, unbalanced, and disconnected bipartite graphs"
    (let [k33 (jaal/from-edges :undirected
                               [[:l1 :r1] [:l1 :r2] [:l1 :r3]
                                [:l2 :r1] [:l2 :r2] [:l2 :r3]
                                [:l3 :r1] [:l3 :r2] [:l3 :r3]])
          ;; Path requiring augmenting path reversal
          path6 (jaal/from-edges :undirected
                                 [[1 2] [2 3] [3 4] [4 5] [5 6]])
          disc  (-> (jaal/from-edges :undirected [[:a :b] [:c :d] [:c :e]])
                    (jaal/add-node :iso))]
      (let [r1 (matching/hopcroft-karp k33)
            r2 (matching/hopcroft-karp path6)
            r3 (matching/hopcroft-karp disc)]
        (is (= 3 (:size r1)))
        (is (valid-matching? k33 r1))
        (is (= 3 (:size r2)))
        (is (valid-matching? path6 r2))
        (is (= 2 (:size r3)))
        (is (valid-matching? disc r3)))))

  (testing "non-bipartite graphs return nil"
    (let [tri (jaal/from-edges :undirected [[1 2] [2 3] [3 1]])
          c5  (jaal/from-edges :undirected [[1 2] [2 3] [3 4] [4 5] [5 1]])
          lp  (jaal/from-edges :undirected [[1 1]])]
      (is (nil? (matching/hopcroft-karp tri)))
      (is (nil? (matching/hopcroft-karp c5)))
      (is (nil? (matching/hopcroft-karp lp)))))

  (testing "directed graph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                          #"undirected"
                          (matching/hopcroft-karp (jaal/directed))))))

;; =============================================================================
;; Hungarian (Kuhn-Munkres): Weighted Bipartite Matching
;; =============================================================================

(deftest hungarian-test
  (testing "empty graph"
    (is (= {:matching {} :pairs [] :size 0 :total-weight 0}
           (matching/hungarian (jaal/undirected)))))

  (testing "classic 3x3 assignment problem in :min and :max modes"
    ;; Cost matrix:
    ;;      r1  r2  r3
    ;; l1 [  9   2   7 ]
    ;; l2 [  6   4   3 ]
    ;; l3 [  5   8   1 ]
    ;; Min: l1-r2(2) + l2-r1(6) + l3-r3(1) = 9 (or l1-r2(2) + l2-r3(3) + l3-r1(5) = 10) => min = 9
    ;; Max: l1-r1(9) + l2-r3(3) + l3-r2(8) = 20 (or l1-r3(7) + l2-r1(6) + l3-r2(8) = 21) => max = 21
    (let [g (jaal/from-edges :undirected
                             [[:l1 :r1 9] [:l1 :r2 2] [:l1 :r3 7]
                              [:l2 :r1 6] [:l2 :r2 4] [:l2 :r3 3]
                              [:l3 :r1 5] [:l3 :r2 8] [:l3 :r3 1]])
          rmin (matching/hungarian g)
          rmax (matching/hungarian g {:mode :max})]
      (is (= 3 (:size rmin) (:size rmax)))
      (is (= 9 (:total-weight rmin)))
      (is (= 21 (:total-weight rmax)))
      (is (valid-matching? g rmin))
      (is (valid-matching? g rmax))))

  (testing "rectangular and sparse bipartite graphs with negative weights"
    (let [rect (jaal/from-edges :undirected
                                [[:l1 :r1 10] [:l1 :r2 1] [:l1 :r3 5]
                                 [:l2 :r1 2] [:l2 :r2 8] [:l2 :r3 3]])
          sparse (jaal/from-edges :undirected
                                  [[:l1 :r1 50] [:l2 :r1 1] [:l2 :r2 100]])
          neg  (jaal/from-edges :undirected
                                [[:l1 :r1 -10] [:l1 :r2 -1]
                                 [:l2 :r1 -2] [:l2 :r2 -8]])]
      ;; Rectangular: min = l1-r2(1) + l2-r1(2) = 3; max = l1-r1(10) + l2-r2(8) = 18
      (is (= 3 (:total-weight (matching/hungarian rect {:mode :min}))))
      (is (= 18 (:total-weight (matching/hungarian rect {:mode :max}))))
      ;; Sparse: maximum cardinality is 2 (l1-r1 + l2-r2 = 150), must NOT pick only l2-r1!
      (let [rs (matching/hungarian sparse {:mode :min})]
        (is (= 2 (:size rs)))
        (is (= 150 (:total-weight rs))))
      ;; Negative weights
      (is (= -18 (:total-weight (matching/hungarian neg {:mode :min}))))
      (is (= -3 (:total-weight (matching/hungarian neg {:mode :max})))))

    (testing "non-bipartite returns nil; invalid mode or directed throws"
      (is (nil? (matching/hungarian (jaal/from-edges :undirected [[1 2 1] [2 3 1] [3 1 1]]))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":mode"
                            (matching/hungarian (jaal/undirected) {:mode :avg})))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"undirected"
                            (matching/hungarian (jaal/directed)))))))

;; =============================================================================
;; Edmonds' Blossom: General Undirected Maximum Matching
;; =============================================================================

(deftest blossom-test
  (testing "trivial, odd cycles, and complete graphs"
    (is (= {:matching {} :pairs [] :size 0} (matching/blossom (jaal/undirected))))
    (is (= 0 (:size (matching/blossom (jaal/add-node (jaal/undirected) :a)))))
    (let [c3 (jaal/from-edges :undirected [[1 2] [2 3] [3 1]])
          c5 (jaal/from-edges :undirected [[1 2] [2 3] [3 4] [4 5] [5 1]])
          k5 (jaal/from-edges :undirected
                              (for [i (range 5) j (range (inc i) 5)] [i j]))
          k6 (jaal/from-edges :undirected
                              (for [i (range 6) j (range (inc i) 6)] [i j]))]
      (is (= 1 (:size (matching/blossom c3))))
      (is (= 2 (:size (matching/blossom c5))))
      (is (= 2 (:size (matching/blossom k5))))
      (is (= 3 (:size (matching/blossom k6))))))

  (testing "classic blossom-contraction graph (5-cycle with two stems)"
    ;; 0-1 + 5-cycle (1-2-3-4-5-1) + 3-6 => 7 vertices, max matching = 3 (e.g. 0-1, 3-6, 4-5)
    (let [g   (jaal/from-edges :undirected
                               [[0 1] [1 2] [2 3] [3 4] [4 5] [5 1] [3 6]])
          res (matching/blossom g)]
      (is (= 3 (:size res)))
      (is (valid-matching? g res))))

  (testing "nested / double blossom graph"
    ;; Two odd cycles linked by a bridge plus free stems on both ends:
    ;; 0-1, triangle (1-2-3-1), edge 2-4, 5-cycle (4-5-6-7-8-4), stem 6-9 => 10 vertices, perfect matching = 5
    (let [g   (jaal/from-edges :undirected
                               [[0 1] [1 2] [2 3] [3 1]
                                [2 4] [4 5] [5 6] [6 7] [7 8] [8 4]
                                [6 9]])
          res (matching/blossom g)]
      (is (= 5 (:size res)))
      (is (valid-matching? g res))))

  (testing "directed graph throws"
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                          #"undirected"
                          (matching/blossom (jaal/directed))))))

;; =============================================================================
;; Gale-Shapley: Stable Marriage
;; =============================================================================

(defn- stable-matching?
  [left-prefs right-prefs {:keys [matches reverse]}]
  (let [l-rank (reduce-kv (fn [m l ps] (assoc m l (zipmap ps (range)))) {} left-prefs)
        r-rank (reduce-kv (fn [m r ps] (assoc m r (zipmap ps (range)))) {} right-prefs)]
    (and (every? (fn [[l r]] (= l (get reverse r))) matches)
         (every? (fn [[r l]] (= r (get matches l))) reverse)
         ;; No blocking pair (l, r) that mutually prefer each other over current partners
         (not-any?
          (fn [[l ps]]
            (some (fn [r]
                    (let [cur-r (get matches l)
                          cur-l (get reverse r)
                          r-rk  (get r-rank r {})
                          l-rk  (get l-rank l {})]
                      (and (contains? r-rk l)
                           (or (nil? cur-r) (< (get l-rk r) (get l-rk cur-r)))
                           (or (nil? cur-l) (< (get r-rk l) (get r-rk cur-l))))))
                  ps))
          left-prefs))))

(deftest gale-shapley-test
  (testing "empty preferences"
    (is (= {:matches {} :reverse {}} (matching/gale-shapley {} {}))))

  (testing "classic 3x3 stable marriage is proposer-optimal and stable"
    (let [men   {:m1 [:w1 :w2 :w3]
                 :m2 [:w2 :w1 :w3]
                 :m3 [:w1 :w2 :w3]}
          women {:w1 [:m2 :m1 :m3]
                 :w2 [:m1 :m2 :m3]
                 :w3 [:m1 :m2 :m3]}
          m-opt (matching/gale-shapley men women)
          w-opt (matching/gale-shapley women men)]
      (is (= 3 (count (:matches m-opt))))
      (is (stable-matching? men women m-opt))
      (is (= {:m1 :w1 :m2 :w2 :m3 :w3} (:matches m-opt)))
      ;; Receiver-optimal swaps m1/m2 preferences
      (is (stable-matching? women men w-opt))
      (is (= {:w1 :m2 :w2 :m1 :w3 :m3} (:matches w-opt)))))

  (testing "unequal sizes and incomplete preference lists"
    (let [left  {:a [:x :y]
                 :b [:x]
                 :c [:x :y]}
          right {:x [:b :a]
                 :y [:c :a]}
          res   (matching/gale-shapley left right)]
      (is (= {:b :x :c :y} (:matches res)))
      (is (= {:x :b :y :c} (:reverse res)))
      (is (stable-matching? left right res)))))

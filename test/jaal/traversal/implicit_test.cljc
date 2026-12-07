(ns jaal.traversal.implicit-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.traversal.implicit :as implicit]))

(defn- grid-neighbors
  [width height walls]
  (fn [[x y]]
    (for [[dx dy] [[1 0] [-1 0] [0 1] [0 -1]]
          :let [nx (+ x dx)
                ny (+ y dy)]
          :when (and (<= 0 nx (dec width))
                     (<= 0 ny (dec height))
                     (not (contains? walls [nx ny])))]
      [nx ny])))

(deftest walk-orders-test
  (let [adj {:a [:b :c]
             :b [:d :e]
             :c [:f]
             :d [] :e [] :f []}]
    (testing "BFS explores level by level"
      (is (= [:a :b :c :d :e :f]
             (implicit/walk :a #(get adj % []))))
      (is (= [:a :b :c :d :e :f]
             (implicit/walk :a #(get adj % []) {:order :bfs}))))

    (testing "DFS explores depth-first preserving neighbor order"
      (is (= [:a :b :d :e :c :f]
             (implicit/walk :a #(get adj % []) {:order :depth-first})))
      (is (= [:a :b :d :e :c :f]
             (implicit/walk :a #(get adj % []) {:order :dfs}))))

    (testing "Best-first follows priority-fn"
      (let [scores {:a 0 :b 10 :c 2 :d 1 :e 5 :f 3}]
        (is (= [:a :c :f :b :d :e]
               (implicit/walk :a #(get adj % [])
                              {:order       :best-first
                               :priority-fn (fn [node _meta] (get scores node))})))))

    (testing "Random order visits every reachable node once"
      (let [visited (implicit/walk :a #(get adj % []) {:order :random})]
        (is (= 6 (count visited)))
        (is (= (set (keys adj)) (set visited)))
        (is (= :a (first visited)))))))

(deftest fold-walk-control-and-metadata-test
  (let [adj {1 [2 3]
             2 [4 5]
             3 [6]
             4 [7]
             5 [] 6 [] 7 []}]
    (testing ":stop prunes node's successors without halting traversal"
      (let [within-depth-1
            (implicit/fold-walk
             1
             #(get adj % [])
             []
             (fn [acc node {:keys [depth]}]
               (if (< depth 1)
                 [:continue (conj acc node)]
                 [:stop (conj acc node)])))]
        (is (= [1 2 3] within-depth-1))))

    (testing ":halt aborts entire traversal immediately"
      (let [res (implicit/fold-walk
                 1
                 #(get adj % [])
                 []
                 (fn [acc node _meta]
                   (let [acc' (conj acc node)]
                     (if (= node 3)
                       [:halt acc']
                       [:continue acc']))))]
        (is (= [1 2 3] res))))

    (testing "metadata tracks accurate depth and parent"
      (let [metas (implicit/fold-walk
                   1
                   #(get adj % [])
                   {}
                   (fn [acc node meta]
                     [:continue (assoc acc node meta)]))]
        (is (= {:depth 0 :parent nil} (get metas 1)))
        (is (= {:depth 1 :parent 1} (get metas 2)))
        (is (= {:depth 2 :parent 2} (get metas 4)))
        (is (= {:depth 3 :parent 4} (get metas 7)))))))

(deftest key-fn-deduplication-test
  (testing ":key-fn deduplicates enriched states by canonical key"
    ;; States carry {:pos p :trail [...]}, deduplicated by :pos
    (let [adj     {:a [:b :c] :b [:d] :c [:d] :d []}
          visited (implicit/walk
                   {:pos :a :steps 0}
                   (fn [{:keys [pos steps]}]
                     (map (fn [n] {:pos n :steps (inc steps)}) (get adj pos [])))
                   {:order  :bfs
                    :key-fn :pos})]
      (is (= 4 (count visited)))
      (is (= #{:a :b :c :d} (set (map :pos visited)))))))

(deftest walk-until-and-find-path-test
  (testing "walk-until halts inclusively when pred matches"
    (is (= [0 1 2 3]
           (implicit/walk-until 0 (fn [n] [(inc n)]) #(= % 3)))))

  (testing "find-path solves a 2D grid with walls"
    (let [walls #{[1 0] [1 1]}
          path  (implicit/find-path [0 0] (grid-neighbors 3 3 walls) #(= % [2 0]))]
      (is (= [0 0] (first path)))
      (is (= [2 0] (last path)))
      ;; Must route around wall at [1 0], [1 1] via y=2: 6 edges -> 7 states
      (is (= 7 (count path)))))

  (testing "find-path returns nil when unreachable"
    (let [walls #{[1 0] [1 1] [1 2]}]
      (is (nil? (implicit/find-path [0 0] (grid-neighbors 3 3 walls) #(= % [2 0]))))))

  (testing "find-path handles start == goal and nil/false states"
    (is (= [0] (implicit/find-path 0 (fn [_] []) zero?)))
    (is (= [false nil] (implicit/find-path false {false [nil]} nil?)))))

(deftest validation-errors-test
  (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"Invalid traversal order"
                        (implicit/walk 1 (constantly []) {:order :bogus})))
  (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #":priority-fn is required"
                        (implicit/walk 1 (constantly []) {:order :best-first})))
  (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) #"Invalid walk control"
                        (implicit/fold-walk 1 (constantly []) [] (fn [acc _ _] [:weird acc])))))

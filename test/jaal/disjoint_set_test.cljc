(ns jaal.disjoint-set-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.disjoint-set :as dsu]))

;; =============================================================================
;; Creation & Add
;; =============================================================================

(deftest creation-and-add-test
  (testing "new disjoint set is empty"
    (let [d (dsu/disjoint-set)]
      (is (= 0 (dsu/size d)))
      (is (= 0 (dsu/set-count d)))
      (is (= [] (dsu/sets d)))))

  (testing "add single, multiple, and duplicate elements"
    (let [d (-> (dsu/disjoint-set)
                (dsu/add 1)
                (dsu/add 2)
                (dsu/add 3)
                (dsu/add 1))]
      (is (= 3 (dsu/size d)))
      (is (= 3 (dsu/set-count d)))
      (let [[d1 r1] (dsu/find d 1)
            [d2 r2] (dsu/find d1 2)
            [_  r3] (dsu/find d2 3)]
        (is (= 1 r1))
        (is (= 2 r2))
        (is (= 3 r3))))))

;; =============================================================================
;; Find & Auto-add
;; =============================================================================

(deftest find-test
  (testing "find on nonexistent element auto-adds it"
    (let [d       (dsu/disjoint-set)
          [d1 r1] (dsu/find d 42)
          [_  r2] (dsu/find d1 42)]
      (is (= 42 r1))
      (is (= 42 r2))
      (is (= 1 (dsu/size d1)))))

  (testing "find and union handle nil and false elements"
    (let [d       (-> (dsu/disjoint-set)
                      (dsu/union nil false))
          [d1 r1] (dsu/find d nil)
          [_  r2] (dsu/find d1 false)]
      (is (= r1 r2))
      (is (= 2 (dsu/size d)))
      (is (= 1 (dsu/set-count d))))))

;; =============================================================================
;; Union, Path Compression & Union by Rank
;; =============================================================================

(deftest union-test
  (testing "union two elements and chains"
    (let [d (-> (dsu/disjoint-set)
                (dsu/union 1 2)
                (dsu/union 2 3)
                (dsu/union 1 2)
                (dsu/union 2 1))]
      (is (= 3 (dsu/size d)))
      (is (= 1 (dsu/set-count d)))
      (let [[d1 r1] (dsu/find d 1)
            [d2 r2] (dsu/find d1 2)
            [_  r3] (dsu/find d2 3)]
        (is (= r1 r2))
        (is (= r2 r3)))))

  (testing "multiple separate components and merging"
    (let [d (-> (dsu/disjoint-set)
                (dsu/union 1 2)
                (dsu/union 3 4)
                (dsu/union 5 6))]
      (is (= 3 (dsu/set-count d)))
      (is (true? (second (dsu/connected? d 1 2))))
      (is (true? (second (dsu/connected? d 3 4))))
      (is (false? (second (dsu/connected? d 1 3))))
      (is (false? (second (dsu/connected? d 1 5))))
      (let [merged (dsu/union d 2 3)]
        (is (= 2 (dsu/set-count merged)))
        (is (true? (second (dsu/connected? merged 1 4)))))))

  (testing "path compression flattens parent pointers directly to root"
    ;; Manually build a deep chain 4 -> 3 -> 2 -> 1 to verify compression.
    (let [deep-dsu (dsu/->DisjointSet {1 1, 2 1, 3 2, 4 3} {1 3, 2 2, 3 1, 4 0})
          [compressed root] (dsu/find deep-dsu 4)]
      (is (= 1 root))
      (is (= 1 (get-in compressed [:parents 4])))
      (is (= 1 (get-in compressed [:parents 3])))
      (is (= 1 (get-in compressed [:parents 2])))
      ;; Original remains untouched (persistent).
      (is (= 3 (get-in deep-dsu [:parents 4])))))

  (testing "union by rank attaches shorter tree under taller tree"
    (let [d (-> (dsu/disjoint-set)
                (dsu/union 1 2) ; rank(1) = 1
                (dsu/union 1 3) ; rank(1) = 1
                (dsu/union 4 5) ; rank(4) = 1
                (dsu/union 1 4) ; equal rank -> rank(1) = 2
                (dsu/add 6)
                (dsu/union 6 1))] ; rank(6)=0 < rank(1)=2 -> 6 attaches under 1
      (is (= 1 (dsu/set-count d)))
      (is (= 2 (get-in d [:ranks 1])))
      (is (= 1 (get-in d [:parents 6]))))))

;; =============================================================================
;; Convenience Functions & Generic Types
;; =============================================================================

(deftest convenience-and-generic-types-test
  (testing "from-pairs"
    (is (= 0 (dsu/size (dsu/from-pairs []))))
    (let [d (dsu/from-pairs [[1 2] [3 4] [2 3]])]
      (is (= 4 (dsu/size d)))
      (is (= 1 (dsu/set-count d)))
      (is (true? (second (dsu/connected? d 1 4))))))

  (testing "connected? auto-adds missing elements"
    (let [[d1 conn?] (dsu/connected? (dsu/disjoint-set) :a :b)]
      (is (false? conn?))
      (is (= 2 (dsu/size d1)))))

  (testing "strings and keywords"
    (let [d (-> (dsu/disjoint-set)
                (dsu/add "alice")
                (dsu/add "bob")
                (dsu/add "charlie")
                (dsu/union "alice" "bob"))]
      (is (true? (second (dsu/connected? d "alice" "bob"))))
      (is (false? (second (dsu/connected? d "alice" "charlie"))))))

  (testing "sets partitions all elements cleanly"
    (let [d    (dsu/from-pairs [[1 2] [3 4] [5 6]])
          grps (set (dsu/sets d))]
      (is (= #{#{1 2} #{3 4} #{5 6}} grps)))))

;; =============================================================================
;; Stress Tests
;; =============================================================================

(deftest stress-test
  (testing "100 elements into 10 components of 10"
    (let [d0 (reduce dsu/add (dsu/disjoint-set) (range 1 101))
          d1 (reduce (fn [acc grp]
                       (reduce (fn [a i]
                                 (dsu/union a (inc (* grp 10)) (+ (* grp 10) i 1)))
                               acc
                               (range 1 10)))
                     d0
                     (range 10))]
      (is (= 100 (dsu/size d1)))
      (is (= 10 (dsu/set-count d1)))
      (is (true? (second (dsu/connected? d1 1 10))))
      (is (false? (second (dsu/connected? d1 5 15))))))

  (testing "union 50 elements into one set"
    (let [d (reduce #(dsu/union %1 1 %2) (dsu/disjoint-set) (range 2 51))]
      (is (= 50 (dsu/size d)))
      (is (= 1 (dsu/set-count d)))
      (is (true? (second (dsu/connected? d 1 25))))
      (is (true? (second (dsu/connected? d 25 50)))))))

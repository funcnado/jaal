(ns jaal.internal.pairing-heap-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.internal.pairing-heap :as pq]))

;; =============================================================================
;; Construction & Empty
;; =============================================================================

(deftest construction-and-empty-test
  (testing "default empty min-heap"
    (let [h (pq/heap)]
      (is (pq/empty? h))
      (is (= 0 (pq/size h)))
      (is (nil? (pq/peek h)))
      (is (nil? (pq/pop h)))
      (is (= [] (pq/to-vec h)))))

  (testing "custom comparator creates max-heap"
    (let [h (-> (pq/heap >=)
                (pq/push 5)
                (pq/push 3)
                (pq/push 7))
          [v _] (pq/pop h)]
      (is (not (pq/empty? h)))
      (is (= 7 v)))))

;; =============================================================================
;; Push, Peek, Pop & Size
;; =============================================================================

(deftest push-peek-pop-test
  (testing "pop returns elements in ascending order"
    (let [h (-> (pq/heap)
                (pq/push 5)
                (pq/push 3)
                (pq/push 7))
          _ (is (= 3 (pq/peek h)))
          _ (is (= 3 (pq/size h)))
          [v1 h1] (pq/pop h)
          [v2 h2] (pq/pop h1)
          [v3 h3] (pq/pop h2)]
      (is (= 3 v1))
      (is (= 2 (pq/size h1)))
      (is (= 5 v2))
      (is (= 1 (pq/size h2)))
      (is (= 7 v3))
      (is (pq/empty? h3))
      (is (= 0 (pq/size h3)))
      (is (nil? (pq/pop h3)))))

  (testing "peek does not modify heap"
    (let [h (-> (pq/heap) (pq/push 5) (pq/push 3))]
      (is (= 3 (pq/peek h)))
      (is (= 2 (pq/size h)))
      (is (= 3 (first (pq/pop h))))))

  (testing "duplicates are preserved"
    (let [h (pq/from-seq [3 1 4 1 5 9 2 6 5 3])]
      (is (= 10 (pq/size h)))
      (is (= [1 1 2 3 3 4 5 5 6 9] (pq/to-vec h))))))

;; =============================================================================
;; from-seq, to-vec & Complex Elements
;; =============================================================================

(deftest from-seq-and-complex-elements-test
  (testing "from-seq with default and custom comparators"
    (is (= [1 1 2 3 4 5 6 9]
           (pq/to-vec (pq/from-seq [3 1 4 1 5 9 2 6]))))
    (is (= [5 4 3 1 1]
           (pq/to-vec (pq/from-seq [3 1 4 1 5] >=)))))

  (testing "Dijkstra-style [dist node] vectors"
    (let [h (-> (pq/heap #(<= (first %1) (first %2)))
                (pq/push [5 :a])
                (pq/push [2 :b])
                (pq/push [7 :c]))
          [[dist node] _] (pq/pop h)]
      (is (= 2 dist))
      (is (= :b node))))

  (testing "maps ordered by priority key"
    (let [h (-> (pq/heap #(<= (:priority %1) (:priority %2)))
                (pq/push {:priority 3 :value "c"})
                (pq/push {:priority 1 :value "a"})
                (pq/push {:priority 2 :value "b"}))
          [item _] (pq/pop h)]
      (is (= {:priority 1 :value "a"} item)))))

;; =============================================================================
;; Persistence & Interleaved Operations
;; =============================================================================

(deftest persistence-and-interleaved-test
  (testing "heap is persistent (immutable)"
    (let [h1 (-> (pq/heap) (pq/push 5) (pq/push 3))
          [v1 h2] (pq/pop h1)]
      (is (= 3 v1))
      (is (= 2 (pq/size h1)))
      (is (= 1 (pq/size h2)))
      (is (= 3 (first (pq/pop h1))))))

  (testing "interleaved push and pop maintains order"
    (let [h0 (-> (pq/heap) (pq/push 5) (pq/push 3))
          [v1 h1] (pq/pop h0)
          h2 (-> h1 (pq/push 7) (pq/push 1))
          [v2 h3] (pq/pop h2)
          [v3 _] (pq/pop h3)]
      (is (= 3 v1))
      (is (= 1 v2))
      (is (= 5 v3)))))

;; =============================================================================
;; Merge
;; =============================================================================

(deftest merge-test
  (testing "merging empty heaps"
    (is (pq/empty? (pq/merge (pq/heap) (pq/heap)))))

  (testing "merging empty and non-empty heaps"
    (let [empty-h (pq/heap)
          h2      (-> (pq/heap) (pq/push 4) (pq/push 2))
          m1      (pq/merge empty-h h2)
          m2      (pq/merge h2 empty-h)]
      (is (= 2 (pq/size m1)))
      (is (= [2 4] (pq/to-vec m1)))
      (is (= 2 (pq/size m2)))
      (is (= [2 4] (pq/to-vec m2)))))

  (testing "merging two non-empty heaps"
    (let [h1     (-> (pq/heap) (pq/push 5) (pq/push 3))
          h2     (-> (pq/heap) (pq/push 8) (pq/push 2) (pq/push 6))
          merged (pq/merge h1 h2)]
      (is (= 5 (pq/size merged)))
      (is (= [2 3 5 6 8] (pq/to-vec merged))))))

;; =============================================================================
;; Large & Stack-Safety Stress Tests
;; =============================================================================

(deftest large-and-stack-safety-test
  (testing "1,000 shuffled elements sort accurately"
    (let [elems (shuffle (range 1 1001))
          h     (pq/from-seq elems)]
      (is (= 1000 (pq/size h)))
      (is (= (vec (range 1 1001)) (pq/to-vec h)))))

  (testing "10,000 monotonically ascending pushes do not overflow stack on pop"
    ;; Ascending pushes make all 9,999 subsequent nodes direct children of root 0.
    (let [n 10000
          h (pq/from-seq (range n))
          [v0 h1] (pq/pop h)
          [v1 _]  (pq/pop h1)]
      (is (= 0 v0))
      (is (= 1 v1))
      (is (= (dec n) (pq/size h1))))))

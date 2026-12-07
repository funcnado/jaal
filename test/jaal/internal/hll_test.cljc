(ns jaal.internal.hll-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.internal.hll :as hll]))

(deftest empty-and-singleton-test
  (testing "empty sketch estimates 0"
    (is (= 0 (hll/estimate (hll/hll)))))

  (testing "singleton sketches (including 0 and nil) estimate 1"
    (doseq [x [0 nil 1 :node "hello" [1 2 3]]]
      (is (= 1 (hll/estimate (hll/add (hll/hll) x)))))))

(deftest duplicates-and-persistence-test
  (testing "duplicate additions do not inflate estimate"
    (let [h (hll/add-all (hll/hll) (repeat 500 :same-node))]
      (is (= 1 (hll/estimate h)))))

  (testing "sketch is immutable"
    (let [h1 (hll/add-all (hll/hll) (range 10))
          h2 (hll/add-all h1 (range 10 100))]
      (is (= 10 (hll/estimate h1)))
      (is (> (hll/estimate h2) 80)))))

(deftest cardinality-accuracy-test
  (testing "accurate within expected error bounds across scales"
    (doseq [[n tol] [[10 0.2]
                     [100 0.15]
                     [1000 0.1]
                     [10000 0.1]]]
      (let [est (hll/estimate (hll/add-all (hll/hll) (range n)))
            err (/ (abs (- est n)) (double n))]
        (is (<= err tol)
            (str "Expected estimate " est " within " (* 100 tol) "% of " n))))))

(deftest merge-test
  (testing "merging disjoint sketches approximates sum"
    (let [h1  (hll/add-all (hll/hll) (range 0 500))
          h2  (hll/add-all (hll/hll) (range 500 1000))
          est (hll/estimate (hll/merge h1 h2))]
      (is (<= (abs (- est 1000)) 120))))

  (testing "merging identical sketches preserves estimate"
    (let [h (hll/add-all (hll/hll) (range 250))]
      (is (= h (hll/merge h h)))
      (is (= (hll/estimate h) (hll/estimate (hll/merge h h))))))

  (testing "merging with empty sketch is identity"
    (let [h (hll/add-all (hll/hll) (range 50))]
      (is (= h (hll/merge h (hll/hll))))
      (is (= h (hll/merge (hll/hll) h))))))

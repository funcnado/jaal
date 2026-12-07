(ns jaal.internal.queue-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.internal.queue :as q]))

(deftest creation-and-empty-test
  (testing "empty queue defaults"
    (let [empty-q (q/queue)]
      (is (q/empty? empty-q))
      (is (= 0 (q/size empty-q)))
      (is (nil? (q/peek empty-q)))
      (is (nil? (q/dequeue empty-q)))
      (is (= [] (q/to-vec empty-q)))))

  (testing "populated from collection"
    (let [q1 (q/queue [1 2 3])]
      (is (not (q/empty? q1)))
      (is (= 3 (q/size q1)))
      (is (= 1 (q/peek q1)))
      (is (= [1 2 3] (q/to-vec q1))))))

(deftest fifo-enqueue-dequeue-test
  (testing "strict FIFO order"
    (let [q0 (-> (q/queue)
                 (q/enqueue :a)
                 (q/enqueue :b)
                 (q/enqueue :c))
          [v1 q1] (q/dequeue q0)
          [v2 q2] (q/dequeue q1)
          [v3 q3] (q/dequeue q2)]
      (is (= :a v1))
      (is (= :b v2))
      (is (= :c v3))
      (is (q/empty? q3))
      (is (nil? (q/dequeue q3)))))

  (testing "enqueue-all appends in order"
    (let [q1 (-> (q/queue [1 2])
                 (q/enqueue-all [3 4 5]))]
      (is (= [1 2 3 4 5] (q/to-vec q1)))
      (is (= 5 (q/size q1))))))

(deftest nil-and-false-elements-test
  (testing "dequeue handles nil and false elements cleanly"
    (let [q0 (-> (q/queue)
                 (q/enqueue nil)
                 (q/enqueue false)
                 (q/enqueue :ok))
          [v1 q1] (q/dequeue q0)
          [v2 q2] (q/dequeue q1)
          [v3 q3] (q/dequeue q2)]
      (is (nil? v1))
      (is (false? v2))
      (is (= :ok v3))
      (is (q/empty? q3))
      (is (nil? (q/dequeue q3))))))

(deftest persistence-and-interleaved-test
  (testing "original queue is immutable"
    (let [q1 (q/queue [10 20])
          q2 (q/enqueue q1 30)
          [v q3] (q/dequeue q1)]
      (is (= 10 v))
      (is (= [10 20] (q/to-vec q1)))
      (is (= [10 20 30] (q/to-vec q2)))
      (is (= [20] (q/to-vec q3)))))

  (testing "interleaved operations and large input"
    (let [n  5000
          q0 (q/queue (range n))]
      (is (= n (q/size q0)))
      (is (= (vec (range n))
             (loop [cur q0
                    acc []]
               (if-let [[v nxt] (q/dequeue cur)]
                 (recur nxt (conj acc v))
                 acc)))))))

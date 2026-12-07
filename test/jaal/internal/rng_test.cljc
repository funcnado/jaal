(ns jaal.internal.rng-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.internal.rng :as rng]))

(deftest determinism-and-ranges-test
  (testing "identical seeds produce identical sequences"
    (let [gen-seq (fn [seed]
                    (loop [i   0
                           st  (rng/create seed)
                           acc []]
                      (if (< i 20)
                        (let [[u st'] (rng/next-u32 st)]
                          (recur (inc i) st' (conj acc u)))
                        acc)))]
      (is (= (gen-seq 42) (gen-seq 42)))
      (is (= (gen-seq 0) (gen-seq 0)))
      (is (= (gen-seq -12345) (gen-seq -12345)))
      (is (not= (gen-seq 42) (gen-seq 43)))))

  (testing "next-u32, next-double, and next-int stay within bounds"
    (let [st0 (rng/create 999)]
      (loop [i  0
             st st0]
        (when (< i 200)
          (let [[u st1] (rng/next-u32 st)
                [d st2] (rng/next-double st1)
                [n st3] (rng/next-int st2 17)]
            (is (<= 0 u 4294967295))
            (is (and (<= 0.0 d) (< d 1.0)))
            (is (<= 0 n 16))
            (recur (inc i) st3))))))

  (testing "shuffle preserves exact multiset and is deterministic"
    (let [xs       (vec (range 30))
          [s1 _]   (rng/shuffle (rng/create 7) xs)
          [s2 _]   (rng/shuffle (rng/create 7) xs)]
      (is (= s1 s2))
      (is (= (set xs) (set s1)))
      (is (= (count xs) (count s1)))
      (is (not= xs s1)))))

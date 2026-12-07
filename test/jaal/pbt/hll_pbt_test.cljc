(ns jaal.pbt.hll-pbt-test
  "Property-based tests for jaal.internal.hll semilattice and estimation invariants."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.internal.hll :as hll]))

(defspec merge-commutativity 100
  (prop/for-all [xs (gen/vector gen/small-integer 0 50)
                 ys (gen/vector gen/small-integer 0 50)]
    (let [h1 (hll/add-all (hll/hll) xs)
          h2 (hll/add-all (hll/hll) ys)]
      (= (hll/merge h1 h2) (hll/merge h2 h1)))))

(defspec merge-associativity 100
  (prop/for-all [xs (gen/vector gen/small-integer 0 30)
                 ys (gen/vector gen/small-integer 0 30)
                 zs (gen/vector gen/small-integer 0 30)]
    (let [h1 (hll/add-all (hll/hll) xs)
          h2 (hll/add-all (hll/hll) ys)
          h3 (hll/add-all (hll/hll) zs)]
      (= (hll/merge (hll/merge h1 h2) h3)
         (hll/merge h1 (hll/merge h2 h3))))))

(defspec merge-idempotence-and-identity 100
  (prop/for-all [xs (gen/vector gen/small-integer 0 50)]
    (let [h     (hll/add-all (hll/hll) xs)
          empty (hll/hll)]
      (and (= h (hll/merge h h))
           (= h (hll/merge h empty))
           (= h (hll/merge empty h))))))

(defspec merge-equals-combined-additions 100
  (prop/for-all [xs (gen/vector gen/small-integer 0 50)
                 ys (gen/vector gen/small-integer 0 50)]
    (let [h1     (hll/add-all (hll/hll) xs)
          h2     (hll/add-all (hll/hll) ys)
          direct (hll/add-all (hll/hll) (concat xs ys))]
      (= direct (hll/merge h1 h2)))))

(defspec add-idempotence 100
  (prop/for-all [xs (gen/vector gen/small-integer 0 50)]
    (let [h1 (hll/add-all (hll/hll) xs)
          h2 (hll/add-all h1 xs)]
      (and (= h1 h2)
           (= (hll/estimate h1) (hll/estimate h2))))))

(defspec estimate-monotonicity-under-merge 100
  (prop/for-all [xs (gen/vector gen/small-integer 0 50)
                 ys (gen/vector gen/small-integer 0 50)]
    (let [h1     (hll/add-all (hll/hll) xs)
          h2     (hll/add-all (hll/hll) ys)
          merged (hll/merge h1 h2)]
      (and (<= (hll/estimate h1) (hll/estimate merged))
           (<= (hll/estimate h2) (hll/estimate merged))))))

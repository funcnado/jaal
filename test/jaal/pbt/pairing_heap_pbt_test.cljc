(ns jaal.pbt.pairing-heap-pbt-test
  "Property-based tests for jaal.internal.pairing-heap invariants,
   matching Yog's pairing_heap_test PBT suite."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.internal.pairing-heap :as pq]))

(defn- node-count
  [node]
  (if (nil? node)
    0
    (reduce + 1 (map node-count (:children node)))))

(defn- valid-node?
  [node cmp]
  (if (nil? node)
    true
    (let [v        (:value node)
          children (:children node)]
      (and (every? #(cmp v (:value %)) children)
           (every? #(valid-node? % cmp) children)))))

(defn- valid-heap?
  [h]
  (let [root (:root h)
        sz   (:size h)
        cmp  (:cmp h)]
    (if (nil? root)
      (zero? sz)
      (and (= sz (node-count root))
           (valid-node? root cmp)))))

(defspec popping-all-returns-sorted 100
  (prop/for-all [xs (gen/vector gen/small-integer)]
    (let [h (pq/from-seq xs)]
      (and (valid-heap? h)
           (= (vec (sort xs)) (pq/to-vec h))))))

(defspec custom-max-heap-comparator 100
  (prop/for-all [xs (gen/vector gen/small-integer)]
    (let [h (pq/from-seq xs >=)]
      (and (valid-heap? h)
           (= (vec (sort > xs)) (pq/to-vec h))))))

(defspec peek-matches-first-pop-and-min 100
  (prop/for-all [xs (gen/not-empty (gen/vector gen/small-integer))]
    (let [h          (pq/from-seq xs)
          peek-val   (pq/peek h)
          [pop-v h'] (pq/pop h)]
      (and (valid-heap? h)
           (valid-heap? h')
           (= peek-val pop-v)
           (= peek-val (apply min xs))))))

(defspec push-pop-size-and-heap-invariant 100
  (prop/for-all [ops (gen/vector
                      (gen/one-of
                       [(gen/tuple (gen/return :push) gen/small-integer)
                        (gen/return [:pop])])
                      0 60)]
    (loop [remaining     ops
           h             (pq/heap)
           expected-size 0]
      (if-let [op (first remaining)]
        (let [[kind val] op]
          (case kind
            :push
            (let [h'  (pq/push h val)
                  sz' (inc expected-size)]
              (if (and (valid-heap? h')
                       (= sz' (pq/size h')))
                (recur (rest remaining) h' sz')
                false))

            :pop
            (if-let [[_ h'] (pq/pop h)]
              (let [sz' (dec expected-size)]
                (if (and (valid-heap? h')
                         (= sz' (pq/size h')))
                  (recur (rest remaining) h' sz')
                  false))
              (if (and (valid-heap? h) (zero? expected-size))
                (recur (rest remaining) h 0)
                false))))
        true))))

(defspec merge-preserves-order-size-and-invariants 100
  (prop/for-all [xs (gen/vector gen/small-integer)
                 ys (gen/vector gen/small-integer)]
    (let [h1     (pq/from-seq xs)
          h2     (pq/from-seq ys)
          merged (pq/merge h1 h2)]
      (and (valid-heap? h1)
           (valid-heap? h2)
           (valid-heap? merged)
           (= (+ (count xs) (count ys)) (pq/size merged))
           (= (vec (sort (concat xs ys))) (pq/to-vec merged))))))

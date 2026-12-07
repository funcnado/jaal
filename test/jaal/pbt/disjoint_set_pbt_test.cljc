(ns jaal.pbt.disjoint-set-pbt-test
  "Property-based tests for jaal.disjoint-set equivalence relation invariants,
   matching Yog's disjoint_set_test PBT suite."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.disjoint-set :as dsu]))

(defn- gen-elements-and-pairs
  [min-n max-n max-pairs]
  (gen/bind (gen/vector-distinct (gen/choose -10000 10000)
                                 {:min-elements min-n :max-elements max-n})
            (fn [elems]
              (gen/tuple
               (gen/return elems)
               (gen/vector (gen/tuple (gen/elements elems) (gen/elements elems))
                           0 max-pairs)))))

(defspec reflexivity 100
  (prop/for-all [elems (gen/vector-distinct (gen/choose -10000 10000)
                                            {:min-elements 1 :max-elements 80})]
    (let [d (reduce dsu/add (dsu/disjoint-set) elems)]
      (every? #(true? (second (dsu/connected? d % %))) elems))))

(defspec symmetry 100
  (prop/for-all [[elems pairs] (gen-elements-and-pairs 2 18 15)]
    (let [d (dsu/from-pairs pairs)]
      (every? true?
              (for [x elems
                    y elems]
                (let [[d1 xy] (dsu/connected? d x y)
                      [_  yx] (dsu/connected? d1 y x)]
                  (= xy yx)))))))

(defspec transitivity 100
  (prop/for-all [[elems pairs] (gen-elements-and-pairs 3 12 10)]
    (let [d (dsu/from-pairs pairs)]
      (every? true?
              (for [x elems
                    y elems
                    z elems]
                (let [[d1 xy] (dsu/connected? d x y)
                      [d2 yz] (dsu/connected? d1 y z)
                      [_  xz] (dsu/connected? d2 x z)]
                  (or (not (and xy yz)) xz)))))))

(defspec union-decreases-set-count-iff-distinct 100
  (prop/for-all [[elems pairs] (gen-elements-and-pairs 2 40 30)]
    (let [d0 (reduce dsu/add (dsu/disjoint-set) elems)]
      (loop [remaining pairs
             d         d0]
        (if-let [[x y] (first remaining)]
          (let [before         (dsu/set-count d)
                [d1 connected] (dsu/connected? d x y)
                d2             (dsu/union d1 x y)
                after          (dsu/set-count d2)
                ok?            (if connected
                                 (= before after)
                                 (= after (dec before)))]
            (if ok?
              (recur (rest remaining) d2)
              false))
          true)))))

(defspec partitioning-covers-all-elements-disjointly 100
  (prop/for-all [[elems pairs] (gen-elements-and-pairs 1 40 25)]
    (let [d0        (reduce dsu/add (dsu/disjoint-set) elems)
          d         (reduce (fn [acc [x y]] (dsu/union acc x y)) d0 pairs)
          groups    (dsu/sets d)
          flattened (mapcat seq groups)]
      (and (= (count flattened) (dsu/size d))
           (= (count flattened) (count elems))
           (= (set flattened) (set elems))
           (= (count groups) (dsu/set-count d))
           ;; Every pair within a group is connected
           (every? (fn [grp]
                     (let [[first-el & others] (seq grp)]
                       (every? #(true? (second (dsu/connected? d first-el %))) others)))
                   groups)
           ;; Elements from different groups are disconnected
           (if (> (count groups) 1)
             (let [[g1 g2] groups]
               (every? true?
                       (for [x g1
                             y g2]
                         (false? (second (dsu/connected? d x y))))))
             true)))))

(defspec path-compression-preserves-partition 100
  (prop/for-all [[elems pairs] (gen-elements-and-pairs 1 30 25)]
    (let [d0 (reduce dsu/add (dsu/disjoint-set) elems)
          d1 (reduce (fn [acc [x y]] (dsu/union acc x y)) d0 pairs)
          d2 (reduce (fn [acc x] (first (dsu/find acc x))) d1 elems)]
      (and (= (dsu/set-count d1) (dsu/set-count d2))
           (= (set (dsu/sets d1)) (set (dsu/sets d2)))))))

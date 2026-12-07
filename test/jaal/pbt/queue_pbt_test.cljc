(ns jaal.pbt.queue-pbt-test
  "Property-based tests for jaal.internal.queue FIFO and persistence invariants."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.internal.queue :as q]))

(defspec fifo-roundtrip 100
  (prop/for-all [xs (gen/vector (gen/one-of [gen/small-integer (gen/return nil) gen/boolean]))]
    (let [q0      (q/queue xs)
          drained (loop [cur q0
                         acc []]
                    (if-let [[v nxt] (q/dequeue cur)]
                      (recur nxt (conj acc v))
                      acc))]
      (and (= (count xs) (q/size q0))
           (= xs drained)
           (= xs (q/to-vec q0))))))

(defspec interleaved-ops-match-reference-model 100
  (prop/for-all [ops (gen/vector
                      (gen/one-of
                       [(gen/tuple (gen/return :enqueue) gen/small-integer)
                        (gen/return [:dequeue])])
                      0 60)]
    (loop [remaining ops
           actual    (q/queue)
           model     []]
      (if-let [op (first remaining)]
        (let [[kind val] op]
          (case kind
            :enqueue
            (let [actual' (q/enqueue actual val)
                  model'  (conj model val)]
              (if (and (= (count model') (q/size actual'))
                       (= (first model') (q/peek actual')))
                (recur (rest remaining) actual' model')
                false))

            :dequeue
            (if (empty? model)
              (if (and (q/empty? actual) (nil? (q/dequeue actual)))
                (recur (rest remaining) actual model)
                false)
              (let [[v actual'] (q/dequeue actual)
                    model'      (subvec model 1)]
                (if (and (= (first model) v)
                         (= (count model') (q/size actual')))
                  (recur (rest remaining) actual' model')
                  false)))))
        (= model (q/to-vec actual))))))

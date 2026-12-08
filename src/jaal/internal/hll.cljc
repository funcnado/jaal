(ns ^:no-doc jaal.internal.hll
  "Pure-Clojure HyperLogLog cardinality estimator (`.cljc`).

   Uses `2^10 = 1024` registers (standard error ~3.25%, fixed O(1) space) with
   a portable 32-bit Murmur3 finalizer so hashes behave identically across
   Clojure (JVM) and ClojureScript."
  (:refer-clojure :exclude [merge])
  (:require [clojure.math :as math]))

(def ^:private precision 10)
(def ^:private num-registers 1024)
(def ^:private register-mask (dec num-registers))
(def ^:private remaining-bits (- 32 precision))
(def ^:private alpha (/ 0.7213 (+ 1.0 (/ 1.079 num-registers))))
(def ^:private empty-registers (vec (repeat num-registers 0)))

(defrecord HLL [registers])

(defn- mul32
  "Exact unsigned 32-bit multiplication safe in both JVM 64-bit longs and
   JavaScript IEEE-754 53-bit integer arithmetic."
  [a b]
  (let [a-lo (bit-and a 0xffff)
        a-hi (unsigned-bit-shift-right a 16)
        b-lo (bit-and b 0xffff)
        b-hi (unsigned-bit-shift-right b 16)]
    (bit-and (+ (* a-lo b-lo)
                (bit-shift-left (bit-and (+ (* a-lo b-hi) (* a-hi b-lo)) 0xffff) 16))
             0xffffffff)))

(defn- hash32
  "Portable 32-bit well-mixed hash (Murmur3 finalizer over `clojure.core/hash`).
   Ensures even 0 and nil distribute uniformly across all 32 bits."
  [x]
  (let [h (bit-and (bit-xor (hash x) 0x9e3779b9) 0xffffffff)
        h (bit-xor h (unsigned-bit-shift-right h 16))
        h (mul32 h 0x85ebca6b)
        h (bit-xor h (unsigned-bit-shift-right h 13))
        h (mul32 h 0xc2b2ae35)
        h (bit-xor h (unsigned-bit-shift-right h 16))]
    (bit-and h 0xffffffff)))

(defn- count-leading-zeros
  "Counts leading zeros of `value` within a `bits`-wide unsigned field."
  [value bits]
  (if (zero? value)
    bits
    (loop [b   (dec bits)
           cnt 0]
      (if (zero? (bit-and value (bit-shift-left 1 b)))
        (recur (dec b) (inc cnt))
        cnt))))

(defn hll
  "Creates an empty HyperLogLog sketch (1024 zeroed registers)."
  []
  (->HLL empty-registers))

(defn add
  "Adds element `x` to HyperLogLog sketch `h` in O(1) time."
  [h x]
  (let [hv        (hash32 x)
        idx       (bit-and hv register-mask)
        remaining (unsigned-bit-shift-right hv precision)
        rho       (inc (count-leading-zeros remaining remaining-bits))
        regs      (:registers h)
        curr      (nth regs idx)]
    (if (> rho curr)
      (->HLL (assoc regs idx rho))
      h)))

(defn add-all
  "Adds all elements of `coll` to HyperLogLog sketch `h`."
  [h coll]
  (reduce add h coll))

(defn merge
  "Merges two HyperLogLog sketches by taking the element-wise maximum register."
  [h1 h2]
  (let [r1 (:registers h1)
        r2 (:registers h2)]
    (->HLL
     (loop [i   0
            acc (transient [])]
       (if (< i num-registers)
         (recur (inc i) (conj! acc (max (nth r1 i) (nth r2 i))))
         (persistent! acc))))))

(defn estimate
  "Returns the estimated cardinality of `h` as a non-negative integer.
   Uses linear counting for small cardinalities (<= 2.5 * m) when empty
   registers remain."
  [h]
  (let [regs (:registers h)]
    (loop [i       0
           sum-inv 0.0
           zeros   0]
      (if (< i num-registers)
        (let [r (nth regs i)]
          (recur (inc i)
                 (+ sum-inv (math/pow 2.0 (- r)))
                 (if (zero? r) (inc zeros) zeros)))
        (let [raw (/ (* alpha num-registers num-registers) sum-inv)
              est (if (and (<= raw (* 2.5 num-registers)) (pos? zeros))
                    (* num-registers (math/log (/ (double num-registers) zeros)))
                    raw)]
          (max 0 (math/round est)))))))

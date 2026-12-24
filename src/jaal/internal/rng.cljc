(ns ^:no-doc jaal.internal.rng
  "Pure-functional, `.cljc`-portable deterministic PRNG (Mulberry32).

   Produces bit-for-bit identical sequences across Clojure (JVM),
   ClojureScript, and Babashka with zero mutable state and zero `#?` switches."
  (:refer-clojure :exclude [rand-nth shuffle]))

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

(defn create
  "Creates a deterministic PRNG state from integer `seed`."
  [seed]
  (unsigned-bit-shift-right (bit-and seed 0xffffffff) 0))

(defn next-u32
  "Advances Mulberry32 state, returning `[u32 next-state]` where `u32` is an
   unsigned 32-bit integer in `[0, 2^32 - 1]`."
  [state]
  (let [s   (bit-and (+ state 0x6d2b79f5) 0xffffffff)
        t1  (mul32 (bit-xor s (unsigned-bit-shift-right s 15)) (bit-or s 1))
        t2  (bit-and (bit-xor t1 (bit-and (+ t1 (mul32 (bit-xor t1 (unsigned-bit-shift-right t1 7))
                                                       (bit-or t1 61)))
                                          0xffffffff))
                     0xffffffff)
        out (unsigned-bit-shift-right
             (bit-and (bit-xor t2 (unsigned-bit-shift-right t2 14)) 0xffffffff)
             0)]
    [out (unsigned-bit-shift-right s 0)]))

(defn next-double
  "Returns `[x next-state]` with `x` uniformly distributed in `[0.0, 1.0)`."
  [state]
  (let [[u s'] (next-u32 state)]
    [(/ (double u) 4294967296.0) s']))

(defn next-int
  "Returns `[n next-state]` with `n` in `[0, bound - 1]` (requires `bound > 0`)."
  [state bound]
  (when-not (and (integer? bound) (pos? bound))
    (throw (ex-info (str "bound must be a positive integer, got: " (pr-str bound))
                    {:bound bound})))
  (let [[u s'] (next-u32 state)]
    [(mod u bound) s']))

(defn rand-nth
  "Returns `[element next-state]` chosen from non-empty indexed collection `v`."
  [state v]
  (let [vec-v  (if (vector? v) v (vec v))
        [i s'] (next-int state (count vec-v))]
    [(nth vec-v i) s']))

(defn shuffle
  "Returns `[shuffled-vec next-state]` via Fisher-Yates shuffle."
  [state coll]
  (let [v (vec coll)
        n (count v)]
    (loop [i   (dec n)
           arr (transient v)
           st  state]
      (if (pos? i)
        (let [[j st'] (next-int st (inc i))
              vi      (nth arr i)
              vj      (nth arr j)]
          (recur (dec i)
                 (-> arr (assoc! i vj) (assoc! j vi))
                 st'))
        [(persistent! arr) st]))))

(defn from-opts
  "Creates a PRNG state from `(:seed opts)`, falling back to a random seed
   when no seed is supplied."
  [opts]
  (create (if (some? (:seed opts))
            (:seed opts)
            (rand-int 2147483647))))

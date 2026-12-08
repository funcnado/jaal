(ns jaal.property.wl
  "Weisfeiler-Lehman (1-WL) iterative color refinement and deterministic
   structural graph hashing.

   100% pure `.cljc` with bit-exact 128-bit hex digests across JVM Clojure,
   ClojureScript, and Babashka."
  (:require [clojure.string :as str]
            [jaal.model :as model]))

;; =============================================================================
;; Pure .cljc 128-bit Deterministic Hash (4x 32-bit FNV/Murmur3-mixed lanes)
;; =============================================================================

(defn- u32
  [x]
  (bit-and x 0xffffffff))

(defn- imul32
  "Exact 32-bit unsigned multiplication portable across JVM and JS."
  [a b]
  (let [a  (u32 a)
        b  (u32 b)
        lo (* (bit-and a 0xffff) b)
        hi (bit-shift-left (bit-and (* (unsigned-bit-shift-right a 16) b) 0xffff) 16)]
    (u32 (+ lo hi))))

(defn- mix32
  [h]
  (let [h1 (imul32 (bit-xor h (unsigned-bit-shift-right h 16)) 0x85ebca6b)
        h2 (imul32 (bit-xor h1 (unsigned-bit-shift-right h1 13)) 0xc2b2ae35)]
    (u32 (bit-xor h2 (unsigned-bit-shift-right h2 16)))))

(def ^:private hex-chars
  [\0 \1 \2 \3 \4 \5 \6 \7 \8 \9 \a \b \c \d \e \f])

(defn- char-code-at
  [s i]
  #?(:clj  (int (.charAt ^String s i))
     :cljs (.charCodeAt s i)))

(defn- u32->hex8
  [x]
  (loop [shift 28
         sb    []]
    (if (neg? shift)
      (str/join sb)
      (let [nib (bit-and (unsigned-bit-shift-right x shift) 0xf)]
        (recur (- shift 4) (conj sb (nth hex-chars nib)))))))

(defn- hash-string-128
  "Computes a deterministic 32-char lowercase hex (128-bit) digest of string `s`."
  [s]
  (let [n (count s)]
    (loop [i  0
           h1 0x811c9dc5
           h2 0x9e3779b9
           h3 0x243f6a88
           h4 0xb7e15162]
      (if (>= i n)
        (let [l1 (mix32 (bit-xor h1 n))
              l2 (mix32 (bit-xor h2 (imul32 l1 0x01000193)))
              l3 (mix32 (bit-xor h3 (imul32 l2 0x85ebca6b)))
              l4 (mix32 (bit-xor h4 (imul32 l3 0xc2b2ae35)))]
          (str (u32->hex8 l1) (u32->hex8 l2) (u32->hex8 l3) (u32->hex8 l4)))
        (let [c   (char-code-at s i)
              h1' (imul32 (bit-xor h1 c) 0x01000193)
              h2' (imul32 (bit-xor h2 (+ c (* i 31))) 0x27d4eb2d)
              h3' (imul32 (bit-xor h3 (+ (* c 17) i)) 0x165667b1)
              h4' (imul32 (bit-xor h4 (bit-xor c (u32 (* i 0x9e3779b1)))) 0x9e3779b1)]
          (recur (inc i) (long h1') (long h2') (long h3') (long h4')))))))

;; =============================================================================
;; Weisfeiler-Lehman Color Refinement & Hashing
;; =============================================================================

(defn- default-node-label
  [g u]
  (if (model/undirected? g)
    (let [nbrs (get-in g [:out-edges u])]
      (str (count nbrs) ":" (if (contains? nbrs u) 1 0)))
    (str (model/in-degree g u) ":" (model/out-degree g u)
         ":" (if (model/has-edge? g u u) 1 0))))

(defn node-labels
  "Runs `iterations` rounds of 1-WL neighborhood color refinement on `g` and
   returns `{node label-hex-string}`.

   `opts` (optional map):
   - `:iterations`    — non-negative integer (default `3`)
   - `:node-label-fn` — `(fn [g u] ...)` initial node label (defaults to degree signature)

   Time complexity: O(k * (V + E log V))."
  ([g]
   (node-labels g {}))
  ([g opts]
   (let [iterations    (get opts :iterations 3)
         node-label-fn (get opts :node-label-fn default-node-label)]
     (when-not (and (integer? iterations) (>= iterations 0))
       (throw (ex-info (str "Expected non-negative integer :iterations, got: " (pr-str iterations))
                       {:iterations iterations})))
     (let [undir? (model/undirected? g)
           out    (:out-edges g)
           in     (:in-edges g)
           init   (reduce-kv (fn [m u _]
                               (assoc m u (hash-string-128 (str (node-label-fn g u)))))
                             {}
                             (:nodes g))]
       (loop [i      0
              labels init]
         (if (>= i iterations)
           labels
           (let [next-labels
                 (reduce-kv
                  (fn [m u cur]
                    (let [sig (if undir?
                                (let [ns (sort (map labels (keys (get out u))))]
                                  (str cur "|" (str/join "," ns)))
                                (let [os (sort (map labels (keys (get out u))))
                                      is (sort (map labels (keys (get in u))))]
                                  (str cur "|" (str/join "," os) ";" (str/join "," is))))]
                      (assoc m u (hash-string-128 sig))))
                  {}
                  labels)]
             (recur (inc i) next-labels))))))))

(defn graph-hash
  "Computes a deterministic 32-character lowercase hex structural hash of `g`
   using Weisfeiler-Lehman color refinement.

   Isomorphic graphs (with identical node labels under `:node-label-fn`) always
   produce the exact same hash.

   `opts`: `:iterations` (default `3`), `:node-label-fn`."
  ([g]
   (graph-hash g {}))
  ([g opts]
   (let [labels (node-labels g opts)
         sig    (str (name (:kind g)) "|" (model/order g) "|"
                     (str/join "," (sort (vals labels))))]
     (hash-string-128 sig))))

(defn wl-isomorphic?
  "Checks whether `g1` and `g2` are indistinguishable under the 1-WL test
   (necessary condition for graph isomorphism; for exact isomorphism see
   `jaal.transform/isomorphic?`)."
  ([g1 g2]
   (wl-isomorphic? g1 g2 {}))
  ([g1 g2 opts]
   (and (= (:kind g1) (:kind g2))
        (= (model/order g1) (model/order g2))
        (= (model/edge-count g1) (model/edge-count g2))
        (= (graph-hash g1 opts) (graph-hash g2 opts)))))

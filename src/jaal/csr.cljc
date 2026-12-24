(ns jaal.csr
  "Compressed Sparse Row (`CSRGraph`) — a frozen, read-optimized, zero-dependency
   `.cljc` graph model backed by primitive typed arrays (`int[]`/`double[]` on
   JVM/Babashka and `Int32Array`/`Float64Array` on ClojureScript).

   Each vertex's outgoing (and optional incoming CSC) neighbor slice is stored
   contiguously in sorted ascending index order, enabling:
   - ~10-30x lower memory footprint than persistent dual-adjacency maps
   - O(log deg(u)) binary-search edge lookups (`has-edge?`, `edge-weight`)
   - O(deg(u) + deg(v)) allocation-free two-pointer neighbor intersections
   - O(1) `transpose` when bidirectional (default)
   - Direct dense `0..n-1` ingestion via `from-edges` without materializing
     nested persistent maps, plus seamless `from-graph` / `to-graph` conversion.

   Note: `CSRGraph` is immutable after construction and never mutates its
   backing arrays. Weighted CSR graphs store edge weights as 64-bit floats
   (`double` / `Float64`); unweighted CSR graphs omit the weight array."
  (:require [jaal.model :as model]))

;; =============================================================================
;; Portable Primitive Array Helpers
;; =============================================================================

(defn make-ints
  "Creates a zero-initialized primitive int array (`int[]` / `Int32Array`) of length `n`."
  [n]
  #?(:clj  (int-array (int n))
     :cljs (js/Int32Array. n)))

(defn make-doubles
  "Creates a zero-initialized primitive double array (`double[]` / `Float64Array`) of length `n`."
  [n]
  #?(:clj  (double-array (int n))
     :cljs (js/Float64Array. n)))

(defn make-bytes
  "Creates a zero-initialized primitive byte array (`byte[]` / `Uint8Array`) of length `n`."
  [n]
  #?(:clj  (byte-array (int n))
     :cljs (js/Uint8Array. n)))

(defn- ints-eq?
  [#?(:clj ^ints a :cljs a) #?(:clj ^ints b :cljs b)]
  (cond
    (identical? a b) true
    (or (nil? a) (nil? b)) false
    :else
    (let [n (alength a)]
      (if (not= n (alength b))
        false
        (loop [i 0]
          (cond
            (>= i n) true
            (not= (aget a i) (aget b i)) false
            :else (recur (inc i))))))))

(defn- doubles-eq?
  [#?(:clj ^doubles a :cljs a) #?(:clj ^doubles b :cljs b)]
  (cond
    (identical? a b) true
    (or (nil? a) (nil? b)) false
    :else
    (let [n (alength a)]
      (if (not= n (alength b))
        false
        (loop [i 0]
          (cond
            (>= i n) true
            (not= (aget a i) (aget b i)) false
            :else (recur (inc i))))))))

(defn- ints-hash
  ^long [#?(:clj ^ints a :cljs a)]
  (if (nil? a)
    0
    (let [n (alength a)]
      (loop [i 0 h 1]
        (if (< i n)
          (recur (inc i) (unchecked-add-int (unchecked-multiply-int 31 h) (int (aget a i))))
          (long h))))))

(defn- doubles-hash
  ^long [#?(:clj ^doubles a :cljs a)]
  (if (nil? a)
    0
    (let [n (alength a)]
      (loop [i 0 h 1]
        (if (< i n)
          (recur (inc i) (unchecked-add-int (unchecked-multiply-int 31 h) (int (hash (aget a i)))))
          (long h))))))

;; =============================================================================
;; CSRGraph Type Definition
;; =============================================================================

(declare equiv?)

(defn- csr-hash
  [kind n m out-offsets out-targets out-weights nodes]
  (let [h0 (unchecked-add-int (unchecked-multiply-int 31 (int (hash kind))) (int n))
        h1 (unchecked-add-int (unchecked-multiply-int 31 h0) (int m))
        h2 (unchecked-add-int (unchecked-multiply-int 31 h1) (int (hash nodes)))
        h3 (unchecked-add-int (unchecked-multiply-int 31 h2) (int (ints-hash out-offsets)))
        h4 (unchecked-add-int (unchecked-multiply-int 31 h3) (int (ints-hash out-targets)))
        h5 (unchecked-add-int (unchecked-multiply-int 31 h4) (int (doubles-hash out-weights)))]
    (int h5)))

#?(:bb
   (defrecord CSRGraph
              [kind n m out-offsets out-targets out-weights
               in-offsets in-targets in-weights nodes node->idx])

   :clj
   (deftype CSRGraph
            [kind ^long n ^long m
             ^ints out-offsets ^ints out-targets ^doubles out-weights
             ^ints in-offsets ^ints in-targets ^doubles in-weights
             nodes node->idx]
     clojure.lang.ILookup
     (valAt [this k] (.valAt this k nil))
     (valAt [_ k not-found]
       (case k
         :kind        kind
         :n           n
         :m           m
         :out-offsets out-offsets
         :out-targets out-targets
         :out-weights out-weights
         :in-offsets  in-offsets
         :in-targets  in-targets
         :in-weights  in-weights
         :nodes       nodes
         :node->idx   node->idx
         not-found))
     Object
     (equals [this other]
       (equiv? this other))
     (hashCode [_]
       (int (csr-hash kind n m out-offsets out-targets out-weights nodes)))
     (toString [_]
       (str "#jaal.csr/CSRGraph{:kind " kind
            ", :n " n
            ", :m " m
            ", :weighted? " (some? out-weights)
            ", :bidirectional? " (some? in-offsets)
            "}"))
     clojure.lang.IHashEq
     (hasheq [_]
       (int (csr-hash kind n m out-offsets out-targets out-weights nodes))))

   :cljs
   (deftype CSRGraph
            [kind n m
             out-offsets out-targets out-weights
             in-offsets in-targets in-weights
             nodes node->idx]
     ILookup
     (-lookup [this k] (-lookup this k nil))
     (-lookup [_ k not-found]
       (case k
         :kind        kind
         :n           n
         :m           m
         :out-offsets out-offsets
         :out-targets out-targets
         :out-weights out-weights
         :in-offsets  in-offsets
         :in-targets  in-targets
         :in-weights  in-weights
         :nodes       nodes
         :node->idx   node->idx
         not-found))
     IEquiv
     (-equiv [this other]
       (equiv? this other))
     IHash
     (-hash [_]
       (csr-hash kind n m out-offsets out-targets out-weights nodes))
     IPrintWithWriter
     (-pr-writer [_ writer _opts]
       (-write writer (str "#jaal.csr/CSRGraph{:kind " kind
                           ", :n " n
                           ", :m " m
                           ", :weighted? " (some? out-weights)
                           ", :bidirectional? " (some? in-offsets)
                           "}")))))

(defn csr?
  "Returns `true` if `x` is a `CSRGraph`."
  [x]
  (instance? CSRGraph x))

(defn- ensure-csr!
  [x]
  (when-not (csr? x)
    (throw (ex-info (str "Expected a jaal.csr.CSRGraph, got: " (pr-str x))
                    {:value x}))))

(defn equiv?
  "Portable structural equality check for two `CSRGraph` instances across JVM
   Clojure, ClojureScript, and Babashka. Compares graph kind, node set/order,
   edge structure, and weights."
  [a b]
  (cond
    (identical? a b) true
    (not (and (csr? a) (csr? b))) false
    :else
    (and (= (:kind a) (:kind b))
         (= (:n a) (:n b))
         (= (:m a) (:m b))
         (= (:nodes a) (:nodes b))
         (ints-eq? (:out-offsets a) (:out-offsets b))
         (ints-eq? (:out-targets a) (:out-targets b))
         (doubles-eq? (:out-weights a) (:out-weights b)))))

;; =============================================================================
;; Predicates & Metadata
;; =============================================================================

(defn directed?
  "Returns `true` if `csr` is a directed `CSRGraph`."
  [csr]
  (= :directed (:kind csr)))

(defn undirected?
  "Returns `true` if `csr` is an undirected `CSRGraph`."
  [csr]
  (= :undirected (:kind csr)))

(defn weighted?
  "Returns `true` if `csr` carries a numeric edge-weight array."
  [csr]
  (some? (:out-weights csr)))

(defn bidirectional?
  "Returns `true` if `csr` carries incoming CSC arrays (always `true` for
   undirected graphs and directed graphs built with `:bidirectional? true`)."
  [csr]
  (some? (:in-offsets csr)))

(defn dense?
  "Returns `true` if `csr` uses dense integer node IDs `0..n-1` directly
   (no `nodes` vector or `node->idx` lookup map allocated)."
  [csr]
  (nil? (:nodes csr)))

(defn order
  "Returns the number of nodes in `csr`. O(1)."
  [csr]
  (:n csr))

(defn node-count
  "Returns the number of nodes in `csr` (alias for `order`). O(1)."
  [csr]
  (:n csr))

(defn edge-count
  "Returns the logical number of edges in `csr`. O(1)."
  [csr]
  (:m csr))

(defn nodes
  "Returns a sequence of all node IDs in `csr`."
  [csr]
  (if-let [ns (:nodes csr)]
    (or (seq ns) ())
    (range (:n csr))))

(defn node->idx
  "Maps node ID `id` to its dense integer index `0..n-1`, or `nil` if absent."
  [csr id]
  (if-let [m (:node->idx csr)]
    (get m id)
    (when (and (integer? id) (>= (long id) 0) (< (long id) (long (:n csr))))
      (int id))))

(defn idx->node
  "Maps dense integer index `i` (`0 <= i < n`) back to its node ID."
  [csr i]
  (if-let [ns (:nodes csr)]
    (nth ns i)
    i))

(defn has-node?
  "Returns `true` if `id` is a vertex in `csr`. O(1)."
  [csr id]
  (some? (node->idx csr id)))

;; =============================================================================
;; Internal Sorting, Deduplication & CSC Construction
;; =============================================================================

(defn- insertion-sort-slice!
  "Stable in-place insertion sort of `targets[lo..hi)` (co-sorting optional `weights`)."
  [#?(:clj ^ints targets :cljs targets)
   #?(:clj ^doubles weights :cljs weights)
   ^long lo ^long hi]
  (if (some? weights)
    (loop [i (inc lo)]
      (when (< i hi)
        (let [kt (aget targets i)
              kw (aget weights i)]
          (loop [j (dec i)]
            (if (and (>= j lo) (> (aget targets j) kt))
              (do
                (aset targets (inc j) (aget targets j))
                (aset weights (inc j) (aget weights j))
                (recur (dec j)))
              (do
                (aset targets (inc j) kt)
                (aset weights (inc j) kw)))))
        (recur (inc i))))
    (loop [i (inc lo)]
      (when (< i hi)
        (let [kt (aget targets i)]
          (loop [j (dec i)]
            (if (and (>= j lo) (> (aget targets j) kt))
              (do
                (aset targets (inc j) (aget targets j))
                (recur (dec j)))
              (aset targets (inc j) kt))))
        (recur (inc i))))))

(defn- merge-sort-slice!
  "Stable bottom-up merge sort of `targets[lo..hi)` using reusable scratch arrays."
  [#?(:clj ^ints targets :cljs targets)
   #?(:clj ^doubles weights :cljs weights)
   #?(:clj ^ints tmp-t :cljs tmp-t)
   #?(:clj ^doubles tmp-w :cljs tmp-w)
   lo hi]
  (let [lo  (long lo)
        hi  (long hi)
        len (- hi lo)]
    (if (<= len 24)
      (insertion-sort-slice! targets weights lo hi)
      (do
        ;; Sort small runs of size 16 first with insertion sort
        (loop [s lo]
          (when (< s hi)
            (insertion-sort-slice! targets weights s (min hi (+ s 16)))
            (recur (+ s 16))))
        ;; Merge runs bottom-up
        (loop [width 16]
          (when (< width len)
            (loop [left lo]
              (when (< left hi)
                (let [mid   (min hi (+ left width))
                      right (min hi (+ left width width))]
                  (when (< mid right)
                    (let [n-left (- mid left)]
                      (loop [k 0]
                        (when (< k n-left)
                          (aset tmp-t k (aget targets (+ left k)))
                          (when (some? weights)
                            (aset tmp-w k (aget weights (+ left k))))
                          (recur (inc k))))
                      (loop [i 0 j mid out left]
                        (cond
                          (and (< i n-left) (< j right))
                          (let [ti (aget tmp-t i)
                                tj (aget targets j)]
                            (if (<= ti tj)
                              (do
                                (aset targets out ti)
                                (when (some? weights)
                                  (aset weights out (aget tmp-w i)))
                                (recur (inc i) j (inc out)))
                              (do
                                (aset targets out tj)
                                (when (some? weights)
                                  (aset weights out (aget weights j)))
                                (recur i (inc j) (inc out)))))

                          (< i n-left)
                          (do
                            (aset targets out (aget tmp-t i))
                            (when (some? weights)
                              (aset weights out (aget tmp-w i)))
                            (recur (inc i) j (inc out))))))))
                (recur (+ left width width))))
            (recur (+ width width))))))))

(defn- sort-all-slices!
  "Sorts every vertex's neighbor slice `[offsets[u]..offsets[u+1])` ascending.
   Returns `true` if any duplicate neighbor was found in any slice."
  [^long n
   #?(:clj ^ints offsets :cljs offsets)
   #?(:clj ^ints targets :cljs targets)
   #?(:clj ^doubles weights :cljs weights)]
  (let [max-deg (loop [u 0 md 0]
                  (if (< u n)
                    (let [d (- (aget offsets (inc u)) (aget offsets u))]
                      (recur (inc u) (if (> d md) d md)))
                    md))
        tmp-t   (when (> max-deg 24) (make-ints max-deg))
        tmp-w   (when (and (> max-deg 24) (some? weights)) (make-doubles max-deg))]
    (loop [u 0 dup? false]
      (if (< u n)
        (let [lo (aget offsets u)
              hi (aget offsets (inc u))]
          (when (> (- hi lo) 1)
            (merge-sort-slice! targets weights tmp-t tmp-w lo hi))
          (let [row-dup? (if dup?
                           true
                           (loop [k (inc lo)]
                             (cond
                               (>= k hi) false
                               (= (aget targets (dec k)) (aget targets k)) true
                               :else (recur (inc k)))))]
            (recur (inc u) row-dup?)))
        dup?))))

(defn- compact-duplicates
  "Compacts sorted CSR arrays so duplicate edges per vertex keep only the last
   entry (preserving last-edge-wins semantics). Returns `[new-offsets new-targets new-weights]`."
  [^long n
   #?(:clj ^ints offsets :cljs offsets)
   #?(:clj ^ints targets :cljs targets)
   #?(:clj ^doubles weights :cljs weights)]
  (let [#?(:clj ^ints new-off :cljs new-off) (make-ints (inc n))
        total (loop [u 0 acc 0]
                (if (< u n)
                  (let [lo (aget offsets u)
                        hi (aget offsets (inc u))
                        kept (if (= lo hi)
                               0
                               (loop [k (inc lo) c 1]
                                 (if (< k hi)
                                   (if (= (aget targets k) (aget targets (dec k)))
                                     (recur (inc k) c)
                                     (recur (inc k) (inc c)))
                                   c)))]
                    (aset new-off u (int acc))
                    (recur (inc u) (+ acc kept)))
                  (do
                    (aset new-off n (int acc))
                    acc)))
        #?(:clj ^ints new-t :cljs new-t)     (make-ints total)
        #?(:clj ^doubles new-w :cljs new-w)  (when (some? weights) (make-doubles total))]
    (loop [u 0 out 0]
      (when (< u n)
        (let [lo (aget offsets u)
              hi (aget offsets (inc u))
              out' (if (= lo hi)
                     out
                     (loop [k lo p out]
                       (if (< k hi)
                         (if (and (< (inc k) hi) (= (aget targets k) (aget targets (inc k))))
                           ;; Skip earlier duplicate; rightmost (last-edge-wins) will be written
                           (recur (inc k) p)
                           (do
                             (aset new-t p (aget targets k))
                             (when (some? weights)
                               (aset new-w p (aget weights k)))
                             (recur (inc k) (inc p))))
                         p)))]
          (recur (inc u) out'))))
    [new-off new-t new-w]))

(defn- build-csc-from-csr
  "Builds sorted incoming CSC arrays `[in-offsets in-targets in-weights]` from
   sorted outgoing CSR arrays in O(V + E) time (naturally preserves ascending
   source order since `u` iterates `0..n-1`!)."
  [^long n
   #?(:clj ^ints out-off :cljs out-off)
   #?(:clj ^ints out-t :cljs out-t)
   #?(:clj ^doubles out-w :cljs out-w)]
  (let [total (alength out-t)
        #?(:clj ^ints in-deg :cljs in-deg) (make-ints n)
        #?(:clj ^ints in-off :cljs in-off) (make-ints (inc n))]
    (loop [k 0]
      (when (< k total)
        (let [v (aget out-t k)]
          (aset in-deg v (int (inc (aget in-deg v)))))
        (recur (inc k))))
    (loop [i 0 acc 0]
      (if (< i n)
        (do
          (aset in-off i (int acc))
          (recur (inc i) (+ acc (aget in-deg i))))
        (aset in-off n (int acc))))
    (let [#?(:clj ^ints cursor :cljs cursor) (make-ints n)
          #?(:clj ^ints in-t :cljs in-t)    (make-ints total)
          #?(:clj ^doubles in-w :cljs in-w) (when (some? out-w) (make-doubles total))]
      (loop [i 0]
        (when (< i n)
          (aset cursor i (aget in-off i))
          (recur (inc i))))
      ;; Iterating u from 0..n-1 appends sources in strictly ascending order per target v!
      (loop [u 0]
        (when (< u n)
          (let [lo (aget out-off u)
                hi (aget out-off (inc u))]
            (loop [k lo]
              (when (< k hi)
                (let [v   (aget out-t k)
                      pos (aget cursor v)]
                  (aset in-t pos (int u))
                  (when (some? out-w)
                    (aset in-w pos (aget out-w k)))
                  (aset cursor v (int (inc pos))))
                (recur (inc k)))))
          (recur (inc u))))
      [in-off in-t in-w])))

(defn- count-logical-edges
  ^long [kind ^long n
         #?(:clj ^ints offsets :cljs offsets)
         #?(:clj ^ints targets :cljs targets)]
  (let [total (alength targets)]
    (if (= :directed kind)
      total
      (let [self-loops
            (loop [u 0 sl 0]
              (if (< u n)
                (let [lo (aget offsets u)
                      hi (aget offsets (inc u))
                      has-self? (loop [l lo r (dec hi)]
                                  (if (> l r)
                                    false
                                    (let [mid (unsigned-bit-shift-right (+ l r) 1)
                                          mv  (aget targets mid)]
                                      (cond
                                        (= mv u) true
                                        (< mv u) (recur (inc mid) r)
                                        :else    (recur l (dec mid))))))]
                  (recur (inc u) (if has-self? (inc sl) sl)))
                sl))]
        (+ self-loops (quot (- total self-loops) 2))))))

(defn- dense-int-keys?
  "Returns `true` if map `m` of size `n` has exact integer keys `0..n-1`."
  [m ^long n]
  (loop [i 0]
    (cond
      (>= i n) true
      (contains? m i) (recur (inc i))
      :else false)))

;; =============================================================================
;; Constructors & Conversions
;; =============================================================================

(defn from-graph
  "Compiles a `jaal.model/Graph` into a frozen `CSRGraph`.

   `opts` (optional map):
   - `:bidirectional?` — build incoming CSC arrays for directed graphs so
                         `transpose`, `predecessors`, `in-degree`, and spectral
                         centralities work without repacking (default `true`;
                         undirected graphs always share out/in arrays at zero cost)
   - `:weighted?`      — `:auto` (default: weighted if all edge weights are numbers),
                         `true` (force `double[]` weights, throws on non-numeric),
                         or `false` (unweighted topology-only CSR, saves 8B/edge)
   - `:weight-fn`      — optional `(fn [edge-val]) -> number` extractor when edge
                         data are maps/records

   Time complexity: O(V + E log d). Space complexity: O(V + E)."
  ([g]
   (from-graph g {}))
  ([g opts]
   (let [kind           (:kind g)
         bidirectional? (get opts :bidirectional? true)
         weighted-opt   (get opts :weighted? :auto)
         weight-fn      (:weight-fn opts)
         nodes-map      (:nodes g)
         out-edges      (:out-edges g)
         n              (count nodes-map)
         dense?         (dense-int-keys? nodes-map n)
         nodes-vec      (when-not dense? (vec (keys nodes-map)))
         node->idx-map  (when-not dense?
                          (loop [i 0 m (transient {})]
                            (if (< i n)
                              (recur (inc i) (assoc! m (nth nodes-vec i) i))
                              (persistent! m))))
         #?(:clj ^ints out-off :cljs out-off) (make-ints (inc n))
         total (loop [i 0 acc 0]
                 (if (< i n)
                   (let [u  (if dense? i (nth nodes-vec i))
                         od (count (get out-edges u))]
                     (aset out-off i (int acc))
                     (recur (inc i) (+ acc od)))
                   (do
                     (aset out-off n (int acc))
                     acc)))
         ;; Determine whether to allocate a double[] weights array
         numeric-weights?
         (case weighted-opt
           false false
           true  true
           :auto (and (pos? total)
                      (if (some? weight-fn)
                        true
                        (let [[numeric? other?]
                              (reduce-kv
                               (fn [acc _ nbrs]
                                 (reduce-kv (fn [[nm ot :as a] _ w]
                                              (cond
                                                (number? w) (if nm a [true ot])
                                                (nil? w)    a
                                                :else       (if ot a [nm w])))
                                            acc
                                            nbrs))
                               [false nil]
                               out-edges)]
                          (when (and numeric? (some? other?))
                            (throw (ex-info (str "Mixed numeric and non-numeric edge weights for CSRGraph; "
                                                 "supply :weight-fn or :weighted? false: " (pr-str other?))
                                            {:weight other?})))
                          numeric?)))
           (throw (ex-info (str "Invalid :weighted? option: " (pr-str weighted-opt))
                           {:weighted? weighted-opt})))
         #?(:clj ^ints out-t :cljs out-t)    (make-ints total)
         #?(:clj ^doubles out-w :cljs out-w) (when numeric-weights? (make-doubles total))]
     (loop [i 0]
       (when (< i n)
         (let [u    (if dense? i (nth nodes-vec i))
               nbrs (get out-edges u)]
           (when (seq nbrs)
             (reduce-kv
              (fn [pos v w]
                (let [vi (if dense? (int v) (int (get node->idx-map v)))]
                  (aset out-t (int pos) vi)
                  (when numeric-weights?
                    (let [wv (if (some? weight-fn) (weight-fn w) w)]
                      (when-not (number? wv)
                        (throw (ex-info (str "Non-numeric edge weight for CSRGraph: " (pr-str wv))
                                        {:from u :to v :weight wv})))
                      (aset out-w (int pos) (double wv))))
                  (inc (int pos))))
              (aget out-off i)
              nbrs)))
         (recur (inc i))))
     (sort-all-slices! n out-off out-t out-w)
     (let [m (count-logical-edges kind n out-off out-t)
           [in-off in-t in-w]
           (cond
             (= :undirected kind) [out-off out-t out-w]
             bidirectional?       (build-csc-from-csr n out-off out-t out-w)
             :else                [nil nil nil])]
       (->CSRGraph kind n m out-off out-t out-w in-off in-t in-w nodes-vec node->idx-map)))))

(defn- build-dense-from-edges
  [kind ^long n edges opts]
  (when-not (contains? #{:directed :undirected} kind)
    (throw (ex-info (str "Invalid graph kind: " (pr-str kind)) {:kind kind})))
  (when (neg? n)
    (throw (ex-info (str "Node count n must be non-negative, got: " n) {:n n})))
  (let [bidirectional? (get opts :bidirectional? true)
        weighted-opt   (get opts :weighted? :auto)
        default-weight (double (get opts :default-weight 1.0))
        nodes-vec      (:nodes-vec opts)
        node->idx-map  (:node->idx-map opts)
        undir?         (= :undirected kind)
        edge-vec       (if (vector? edges) edges (vec edges))
        ec             (count edge-vec)
        has-weights?   (case weighted-opt
                         true  true
                         false false
                         :auto (loop [i 0]
                                 (cond
                                   (>= i ec) false
                                   (>= (count (nth edge-vec i)) 3) true
                                   :else (recur (inc i))))
                         (throw (ex-info (str "Invalid :weighted? option: " (pr-str weighted-opt))
                                         {:weighted? weighted-opt})))
        #?(:clj ^ints degs :cljs degs)     (make-ints n)
        #?(:clj ^ints out-off :cljs out-off) (make-ints (inc n))]
    ;; Pass 1: validate indices and count degrees
    (loop [i 0]
      (when (< i ec)
        (let [e  (nth edge-vec i)
              ru (nth e 0)
              rv (nth e 1)]
          (when-not (and (integer? ru) (integer? rv)
                         (>= ru 0) (< ru n) (>= rv 0) (< rv n))
            (throw (ex-info (str "Edge endpoint out of dense range [0, " n "): " [ru rv])
                            {:edge e :n n})))
          (let [u (int ru)
                v (int rv)]
            (aset degs u (int (inc (aget degs u))))
            (when (and undir? (not= u v))
              (aset degs v (int (inc (aget degs v)))))))
        (recur (inc i))))
    ;; Prefix sums
    (let [total (loop [i 0 acc 0]
                  (if (< i n)
                    (do
                      (aset out-off i (int acc))
                      (recur (inc i) (+ acc (aget degs i))))
                    (do
                      (aset out-off n (int acc))
                      acc)))
          #?(:clj ^ints cursor :cljs cursor) (make-ints n)
          #?(:clj ^ints out-t :cljs out-t)   (make-ints total)
          #?(:clj ^doubles out-w :cljs out-w) (when has-weights? (make-doubles total))]
      (loop [i 0]
        (when (< i n)
          (aset cursor i (aget out-off i))
          (recur (inc i))))
      ;; Pass 2: scatter edges
      (loop [i 0]
        (when (< i ec)
          (let [e  (nth edge-vec i)
                u  (int (nth e 0))
                v  (int (nth e 1))
                w  (when has-weights?
                     (if (>= (count e) 3)
                       (let [rv (nth e 2)]
                         (when-not (number? rv)
                           (throw (ex-info (str "Non-numeric edge weight for CSRGraph: " (pr-str rv))
                                           {:edge e})))
                         (double rv))
                       default-weight))
                pu (aget cursor u)]
            (aset out-t pu v)
            (when has-weights? (aset out-w pu (double w)))
            (aset cursor u (int (inc pu)))
            (when (and undir? (not= u v))
              (let [pv (aget cursor v)]
                (aset out-t pv u)
                (when has-weights? (aset out-w pv (double w)))
                (aset cursor v (int (inc pv))))))
          (recur (inc i))))
      ;; Pass 3: stable sort & deduplicate (last-edge-wins)
      (let [dup? (sort-all-slices! n out-off out-t out-w)
            [final-off final-t final-w] (if dup?
                                          (compact-duplicates n out-off out-t out-w)
                                          [out-off out-t out-w])
            m (count-logical-edges kind n final-off final-t)
            [in-off in-t in-w]
            (cond
              undir?         [final-off final-t final-w]
              bidirectional? (build-csc-from-csr n final-off final-t final-w)
              :else          [nil nil nil])]
        (->CSRGraph kind n m final-off final-t final-w
                    in-off in-t in-w nodes-vec node->idx-map)))))

(defn from-edges
  "Builds a frozen `CSRGraph` directly from a sequence of `[u v]` or `[u v weight]`
   tuples, deduplicating parallel edges with last-edge-wins semantics.

   Arities:
   - `(from-edges kind edges)` — arbitrary node IDs
   - `(from-edges kind edges opts)` — arbitrary node IDs with options (`:nodes`
     for isolated vertices, `:weighted?`, `:bidirectional?`, `:default-weight`)
   - `(from-edges kind n edges)` — dense `0..n-1` integer node IDs (zero map overhead!)
   - `(from-edges kind n edges opts)` — dense `0..n-1` with options

   `kind` must be `:directed` or `:undirected`.
   `:weighted?` defaults to `:auto` (weighted if any edge tuple has a 3rd element,
   otherwise unweighted `nil` weight array)."
  ([kind edges]
   (from-edges kind edges {}))
  ([kind n-or-edges edges-or-opts]
   (if (integer? n-or-edges)
     (from-edges kind n-or-edges edges-or-opts {})
     (let [edges    n-or-edges
           opts     edges-or-opts
           extra-ns (:nodes opts)
           edge-vec (if (vector? edges) edges (vec edges))
           [nodes-vec node->idx-map]
           (let [n-acc (transient [])
                 m-acc (transient {})
                 add-id (fn [[nv nm] id]
                          (if (some? (get nm id))
                            [nv nm]
                            (let [idx (count nv)]
                              [(conj! nv id) (assoc! nm id idx)])))
                 [nv1 nm1] (reduce add-id [n-acc m-acc] extra-ns)
                 [nv2 nm2] (reduce (fn [acc e]
                                     (-> acc
                                         (add-id (nth e 0))
                                         (add-id (nth e 1))))
                                   [nv1 nm1]
                                   edge-vec)]
             [(persistent! nv2) (persistent! nm2)])
           n (count nodes-vec)
           dense? (dense-int-keys? node->idx-map n)
           mapped-edges
           (if dense?
             edge-vec
             (mapv (fn [e]
                     (let [u (get node->idx-map (nth e 0))
                           v (get node->idx-map (nth e 1))]
                       (if (>= (count e) 3)
                         [u v (nth e 2)]
                         [u v])))
                   edge-vec))]
       (build-dense-from-edges kind n mapped-edges
                               (if dense?
                                 opts
                                 (assoc opts
                                        :nodes-vec nodes-vec
                                        :node->idx-map node->idx-map))))))
  ([kind n edges opts]
   (build-dense-from-edges kind n edges opts)))

(defn to-graph
  "Converts a `CSRGraph` back into a persistent `jaal.model/Graph`.
   Unweighted CSR edges receive weight `1`. O(V + E)."
  [csr]
  (ensure-csr! csr)
  (let [kind    (:kind csr)
        n       (:n csr)
        undir?  (= :undirected kind)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets csr)
        #?(:clj ^ints out-t :cljs out-t)     (:out-targets csr)
        #?(:clj ^doubles out-w :cljs out-w)  (:out-weights csr)
        nodes-v (:nodes csr)
        g0      (loop [i 0 g (model/new-graph kind)]
                  (if (< i n)
                    (recur (inc i) (model/add-node g (if (some? nodes-v) (nth nodes-v i) i)))
                    g))]
    (loop [u 0 g g0]
      (if (< u n)
        (let [u-id (if (some? nodes-v) (nth nodes-v u) u)
              lo   (aget out-off u)
              hi   (aget out-off (inc u))
              g'   (loop [k lo acc g]
                     (if (< k hi)
                       (let [v (aget out-t k)]
                         (if (and undir? (> u v))
                           (recur (inc k) acc)
                           (let [v-id (if (some? nodes-v) (nth nodes-v v) v)
                                 w    (if (some? out-w) (aget out-w k) 1)]
                             (recur (inc k) (model/add-edge acc u-id v-id w)))))
                       acc))]
          (recur (inc u) g'))
        g))))

(defn ensure-bidirectional
  "Ensures `csr` has incoming CSC arrays populated. Returns `csr` unchanged in
   O(1) if already bidirectional (or undirected), otherwise builds CSC in O(V + E)."
  [csr]
  (ensure-csr! csr)
  (if (bidirectional? csr)
    csr
    (let [[in-off in-t in-w] (build-csc-from-csr (:n csr)
                                                 (:out-offsets csr)
                                                 (:out-targets csr)
                                                 (:out-weights csr))]
      (->CSRGraph (:kind csr) (:n csr) (:m csr)
                  (:out-offsets csr) (:out-targets csr) (:out-weights csr)
                  in-off in-t in-w
                  (:nodes csr) (:node->idx csr)))))

(defn transpose
  "Reverses all edge directions in O(1) time when `csr` is bidirectional
   (or O(V + E) if incoming CSC arrays must be constructed first).
   No-op for undirected graphs."
  [csr]
  (ensure-csr! csr)
  (if (undirected? csr)
    csr
    (let [bi (ensure-bidirectional csr)]
      (->CSRGraph :directed (:n bi) (:m bi)
                  (:in-offsets bi) (:in-targets bi) (:in-weights bi)
                  (:out-offsets bi) (:out-targets bi) (:out-weights bi)
                  (:nodes bi) (:node->idx bi)))))

;; =============================================================================
;; Primitive Index-Level Queries (Zero-Allocation)
;; =============================================================================

(defn out-degree-idx
  "Returns the out-degree of dense vertex index `u`. O(1)."
  ^long [csr ^long u]
  (let [#?(:clj ^ints off :cljs off) (:out-offsets csr)]
    (- (aget off (inc u)) (aget off u))))

(defn in-degree-idx
  "Returns the in-degree of dense vertex index `u`. O(1) on bidirectional CSR;
   otherwise rebuilds the incoming arrays on EVERY call (O(V + E)). Call
   `ensure-bidirectional` once up front when querying in a loop."
  ^long [csr ^long u]
  (let [bi (if (bidirectional? csr) csr (ensure-bidirectional csr))
        #?(:clj ^ints off :cljs off) (:in-offsets bi)]
    (- (aget off (inc u)) (aget off u))))

(defn- binary-search-target
  ^long [#?(:clj ^ints targets :cljs targets) ^long lo ^long hi ^long v]
  (loop [l lo r (dec hi)]
    (if (> l r)
      -1
      (let [mid (unsigned-bit-shift-right (+ l r) 1)
            mv  (aget targets mid)]
        (cond
          (= mv v) mid
          (< mv v) (recur (inc mid) r)
          :else    (recur l (dec mid)))))))

(defn has-edge-idx?
  "Returns `true` if edge `u -> v` exists between dense indices `u` and `v`. O(log deg(u))."
  [csr ^long u ^long v]
  (let [n (:n csr)]
    (if (or (neg? u) (>= u n) (neg? v) (>= v n))
      false
      (let [#?(:clj ^ints off :cljs off) (:out-offsets csr)
            #?(:clj ^ints tgt :cljs tgt) (:out-targets csr)]
        (>= (binary-search-target tgt (aget off u) (aget off (inc u)) v) 0)))))

(defn edge-weight-idx
  "Returns the weight of edge `u -> v` between dense indices `u` and `v`
   (`1` for unweighted CSR graphs), or `not-found` (default `nil`) if absent.
   O(log deg(u))."
  ([csr ^long u ^long v]
   (edge-weight-idx csr u v nil))
  ([csr ^long u ^long v not-found]
   (let [n (:n csr)]
     (if (or (neg? u) (>= u n) (neg? v) (>= v n))
       not-found
       (let [#?(:clj ^ints off :cljs off) (:out-offsets csr)
             #?(:clj ^ints tgt :cljs tgt) (:out-targets csr)
             pos (binary-search-target tgt (aget off u) (aget off (inc u)) v)]
         (if (neg? pos)
           not-found
           (if-let [#?(:clj ^doubles w :cljs w) (:out-weights csr)]
             (aget w pos)
             1)))))))

(defn common-neighbor-count-idx
  "Counts shared outgoing neighbors between dense indices `u` and `v` using an
   allocation-free two-pointer merge over sorted neighbor slices.
   O(deg(u) + deg(v))."
  ^long [csr ^long u ^long v]
  (let [#?(:clj ^ints off :cljs off) (:out-offsets csr)
        #?(:clj ^ints tgt :cljs tgt) (:out-targets csr)
        hi-u (aget off (inc u))
        hi-v (aget off (inc v))]
    (loop [i (aget off u) j (aget off v) cnt 0]
      (if (and (< i hi-u) (< j hi-v))
        (let [tu (aget tgt i)
              tv (aget tgt j)]
          (cond
            (= tu tv) (recur (inc i) (inc j) (inc cnt))
            (< tu tv) (recur (inc i) j cnt)
            :else     (recur i (inc j) cnt)))
        cnt))))

;; =============================================================================
;; Node-ID Queries (Mirroring `jaal.model`)
;; =============================================================================

(defn out-degree
  "Returns the out-degree of node `id` (or `0` if absent). O(1)."
  [csr id]
  (if-let [u (node->idx csr id)]
    (out-degree-idx csr u)
    0))

(defn in-degree
  "Returns the in-degree of node `id` (or `0` if absent). O(1) when bidirectional."
  [csr id]
  (if-let [u (node->idx csr id)]
    (in-degree-idx csr u)
    0))

(defn has-edge?
  "Returns `true` if edge `src -> dst` exists in `csr`. O(log deg(src))."
  [csr src dst]
  (let [u (node->idx csr src)
        v (node->idx csr dst)]
    (if (and (some? u) (some? v))
      (has-edge-idx? csr u v)
      false)))

(defn edge-weight
  "Returns the weight of edge `src -> dst` (`1` for unweighted CSR graphs),
   or `not-found` (default `nil`) if absent. O(log deg(src))."
  ([csr src dst]
   (edge-weight csr src dst nil))
  ([csr src dst not-found]
   (let [u (node->idx csr src)
         v (node->idx csr dst)]
     (if (and (some? u) (some? v))
       (edge-weight-idx csr u v not-found)
       not-found))))

(defn- slice->map
  [csr #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   #?(:clj ^doubles w :cljs w)
   u]
  (let [u  (long u)
        lo (aget off u)
        hi (aget off (inc u))
        ns (:nodes csr)]
    (loop [k lo m (transient {})]
      (if (< k hi)
        (let [v  (aget tgt k)
              id (if (some? ns) (nth ns v) v)
              wv (if (some? w) (aget w k) 1)]
          (recur (inc k) (assoc! m id wv)))
        (persistent! m)))))

(defn- slice->ids
  [csr #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   ^long u]
  (let [lo (aget off u)
        hi (aget off (inc u))
        ns (:nodes csr)]
    (loop [k lo v (transient [])]
      (if (< k hi)
        (let [idx (aget tgt k)]
          (recur (inc k) (conj! v (if (some? ns) (nth ns idx) idx))))
        (persistent! v)))))

(defn successors
  "Returns a map `{dst weight}` of outgoing neighbors of `id` (weight `1` if unweighted)."
  [csr id]
  (if-let [u (node->idx csr id)]
    (slice->map csr (:out-offsets csr) (:out-targets csr) (:out-weights csr) u)
    {}))

(defn predecessors
  "Returns a map `{src weight}` of incoming neighbors of `id` (weight `1` if unweighted).
   On a non-bidirectional CSR this rebuilds the incoming arrays per call; use
   `ensure-bidirectional` once before looping."
  [csr id]
  (if-let [u (node->idx csr id)]
    (let [bi (ensure-bidirectional csr)]
      (slice->map bi (:in-offsets bi) (:in-targets bi) (:in-weights bi) u))
    {}))

(defn neighbors
  "Returns a map `{nbr weight}` of all neighbors connected to `id`.
   For undirected graphs, identical to `successors`. For directed graphs, merges
   predecessors and successors with outgoing weights taking precedence."
  [csr id]
  (if (undirected? csr)
    (successors csr id)
    (merge (predecessors csr id) (successors csr id))))

(defn successor-ids
  "Returns a vector of outgoing neighbor node IDs of `id`."
  [csr id]
  (if-let [u (node->idx csr id)]
    (slice->ids csr (:out-offsets csr) (:out-targets csr) u)
    []))

(defn predecessor-ids
  "Returns a vector of incoming neighbor node IDs of `id`.
   On a non-bidirectional CSR this rebuilds the incoming arrays per call; use
   `ensure-bidirectional` once before looping."
  [csr id]
  (if-let [u (node->idx csr id)]
    (let [bi (ensure-bidirectional csr)]
      (slice->ids bi (:in-offsets bi) (:in-targets bi) u))
    []))

(defn neighbor-ids
  "Returns a vector of all connected neighbor node IDs of `id`."
  [csr id]
  (if (undirected? csr)
    (successor-ids csr id)
    (vec (keys (neighbors csr id)))))

(defn common-neighbor-count
  "Counts shared outgoing neighbors of `u-id` and `v-id` in O(deg(u) + deg(v))
   time with zero intermediate set allocations."
  [csr u-id v-id]
  (let [u (node->idx csr u-id)
        v (node->idx csr v-id)]
    (if (and (some? u) (some? v))
      (common-neighbor-count-idx csr u v)
      0)))

(defn common-neighbors
  "Returns a vector of shared outgoing neighbor node IDs of `u-id` and `v-id`
   in O(deg(u) + deg(v)) time."
  [csr u-id v-id]
  (let [u (node->idx csr u-id)
        v (node->idx csr v-id)]
    (if-not (and (some? u) (some? v))
      []
      (let [#?(:clj ^ints off :cljs off) (:out-offsets csr)
            #?(:clj ^ints tgt :cljs tgt) (:out-targets csr)
            ns   (:nodes csr)
            hi-u (aget off (inc u))
            hi-v (aget off (inc v))]
        (loop [i (aget off u) j (aget off v) acc (transient [])]
          (if (and (< i hi-u) (< j hi-v))
            (let [tu (aget tgt i)
                  tv (aget tgt j)]
              (cond
                (= tu tv) (recur (inc i) (inc j)
                                 (conj! acc (if (some? ns) (nth ns tu) tu)))
                (< tu tv) (recur (inc i) j acc)
                :else     (recur i (inc j) acc)))
            (persistent! acc)))))))

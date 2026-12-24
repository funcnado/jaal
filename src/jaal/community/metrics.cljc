(ns jaal.community.metrics
  "Community quality metrics and graph clustering statistics:
   - Partition utilities: `normalize-partition`
   - Quality & comparison: `modularity`, `nmi` (Normalized Mutual Information)
   - Density: `density`, `community-density`, `average-community-density`
   - Clustering & triangles: `clustering-coefficient`,
     `average-clustering-coefficient`, `transitivity`, `count-triangles`,
     `triangles-per-node`"
  (:require [clojure.math :as math]
            [jaal.csr :as csr]
            [jaal.model :as model]))

;; =============================================================================
;; Partition Normalization Helper
;; =============================================================================

(defn normalize-partition
  "Normalizes `{node raw-comm-id}` into canonical result map:
   `{:assignments {node 0..k-1}, :communities {cid #{nodes}}, :num-communities k}`."
  [assignments]
  (if (empty? assignments)
    {:assignments {} :communities {} :num-communities 0}
    (let [[id-map _] (reduce-kv (fn [[im nxt] _ raw-c]
                                  (if (contains? im raw-c)
                                    [im nxt]
                                    [(assoc im raw-c nxt) (inc nxt)]))
                                [{} 0]
                                assignments)
          norm-asgn  (reduce-kv (fn [m u raw-c] (assoc m u (get id-map raw-c)))
                                {}
                                assignments)
          comms      (reduce-kv (fn [m u cid] (update m cid (fnil conj #{}) u))
                                {}
                                norm-asgn)]
      {:assignments     norm-asgn
       :communities     comms
       :num-communities (count comms)})))

(defn- extract-assignments
  [partition-or-map]
  (if (and (map? partition-or-map) (contains? partition-or-map :assignments))
    (:assignments partition-or-map)
    partition-or-map))

;; =============================================================================
;; Modularity (Newman-Girvan, Weighted, Optional Resolution Gamma)
;; =============================================================================

(defn- csr-modularity
  "Zero-map primitive-array Newman-Girvan modularity over a `CSRGraph`."
  [g asgn gamma weight-fn custom-wfn?]
  (let [gamma  (double gamma)
        n      (long (:n g))
        ns     (:nodes g)
        undir? (csr/undirected? g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^doubles out-w :cljs out-w)  (:out-weights g)
        unw?   (nil? out-w)
        #?(:clj ^ints comm-of :cljs comm-of) (csr/make-ints n)
        ;; Map each vertex to dense community index 0..k-1 (or -1 if unassigned)
        k      (loop [i 0 c-map (transient {}) next-c 0]
                 (if (< i n)
                   (let [u-id (if (some? ns) (nth ns i) i)
                         raw  (get asgn u-id ::none)]
                     (if (= raw ::none)
                       (do
                         (aset comm-of i (int -1))
                         (recur (inc i) c-map next-c))
                       (if-let [ci (get c-map raw)]
                         (do
                           (aset comm-of i (int ci))
                           (recur (inc i) c-map next-c))
                         (do
                           (aset comm-of i (int next-c))
                           (recur (inc i) (assoc! c-map raw next-c) (inc next-c))))))
                   next-c))]
    (if undir?
      (let [#?(:clj ^doubles comm-tot :cljs comm-tot) (csr/make-doubles k)
            #?(:clj ^doubles comm-in :cljs comm-in)   (csr/make-doubles k)
            two-m
            (loop [u 0 tm 0.0]
              (if (< u n)
                (let [cu  (aget comm-of u)
                      lo  (aget out-off u)
                      hi  (aget out-off (inc u))
                      du  (loop [j lo s 0.0]
                            (if (< j hi)
                              (let [v  (aget out-tgt j)
                                    rw (if unw? 1 (aget out-w j))
                                    wf (double (if custom-wfn? (weight-fn rw) (if unw? 1.0 rw)))
                                    ew (if (= u v) (* 2.0 wf) wf)]
                                (when (and (>= cu 0) (= cu (aget comm-of v)))
                                  (aset comm-in cu (+ (aget comm-in cu) ew)))
                                (recur (inc j) (+ s ew)))
                              s))]
                  (when (>= cu 0)
                    (aset comm-tot cu (+ (aget comm-tot cu) du)))
                  (recur (inc u) (+ tm du)))
                tm))]
        (if (<= two-m 0.0)
          0.0
          (loop [c 0 q 0.0]
            (if (< c k)
              (let [tot (aget comm-tot c)
                    inw (aget comm-in c)
                    r   (/ tot two-m)]
                (recur (inc c) (+ q (- (/ inw two-m) (* gamma r r)))))
              q))))
      (let [#?(:clj ^doubles comm-out :cljs comm-out) (csr/make-doubles k)
            #?(:clj ^doubles comm-in :cljs comm-in)   (csr/make-doubles k)
            #?(:clj ^doubles comm-int :cljs comm-int) (csr/make-doubles k)
            m
            (loop [u 0 tot 0.0]
              (if (< u n)
                (let [cu  (aget comm-of u)
                      lo  (aget out-off u)
                      hi  (aget out-off (inc u))
                      du  (loop [j lo s 0.0]
                            (if (< j hi)
                              (let [v  (aget out-tgt j)
                                    cv (aget comm-of v)
                                    rw (if unw? 1 (aget out-w j))
                                    wf (double (if custom-wfn? (weight-fn rw) (if unw? 1.0 rw)))]
                                (when (>= cv 0)
                                  (aset comm-in cv (+ (aget comm-in cv) wf)))
                                (when (and (>= cu 0) (= cu cv))
                                  (aset comm-int cu (+ (aget comm-int cu) wf)))
                                (recur (inc j) (+ s wf)))
                              s))]
                  (when (>= cu 0)
                    (aset comm-out cu (+ (aget comm-out cu) du)))
                  (recur (inc u) (+ tot du)))
                tot))]
        (if (<= m 0.0)
          0.0
          (let [m2 (* m m)]
            (loop [c 0 q 0.0]
              (if (< c k)
                (let [ec (aget comm-int c)
                      oc (aget comm-out c)
                      ic (aget comm-in c)]
                  (recur (inc c) (+ q (- (/ ec m) (* gamma (/ (* oc ic) m2))))))
                q))))))))

(defn modularity
  "Computes Newman-Girvan modularity `Q` of `partition` (either a result map
   with `:assignments` or a `{node comm-id}` map) on `g`.

   `opts` (optional map):
   - `:resolution` — resolution parameter `gamma` (default `1.0`)
   - `:weight-fn`  — extracts numeric weight from edge data (default `(fn [w] (if (number? w) (double w) 1.0))`)

   Returns `0.0` for empty or edgeless graphs."
  ([g partition] (modularity g partition {}))
  ([g partition opts]
   (let [asgn       (extract-assignments partition)
         gamma      (double (get opts :resolution 1.0))
         custom-wf? (contains? opts :weight-fn)
         weight-fn  (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))]
     (if (csr/csr? g)
       (csr-modularity g asgn gamma weight-fn custom-wf?)
       (let [out    (:out-edges g)
             undir? (model/undirected? g)]
         (if undir?
           ;; Undirected: 2m = sum_{u,v} A_{uv} (self-loop counted twice to match standard degree)
           (let [[two-m degs]
                 (reduce-kv (fn [[tm dm] u nbrs]
                              (let [du (reduce-kv (fn [s v w]
                                                    (let [wf (weight-fn w)]
                                                      (+ s (if (= u v) (* 2.0 wf) wf))))
                                                  0.0
                                                  nbrs)]
                                [(+ tm du) (assoc dm u du)]))
                            [0.0 {}]
                            out)]
             (if (<= two-m 0.0)
               0.0
               (let [comm-tot (reduce-kv (fn [m u du]
                                           (if (contains? asgn u)
                                             (update m (get asgn u) (fnil + 0.0) du)
                                             m))
                                         {}
                                         degs)
                     comm-in  (reduce-kv (fn [m u nbrs]
                                           (let [cu (get asgn u ::none)]
                                             (if (= ::none cu)
                                               m
                                               (reduce-kv (fn [acc v w]
                                                            (if (= cu (get asgn v ::other))
                                                              (let [wf (weight-fn w)]
                                                                (update acc cu (fnil + 0.0)
                                                                        (if (= u v) (* 2.0 wf) wf)))
                                                              acc))
                                                          m
                                                          nbrs))))
                                         {}
                                         out)]
                 (reduce-kv (fn [q cid tot]
                              (let [in-w (get comm-in cid 0.0)]
                                (+ q (- (/ in-w two-m)
                                        (* gamma (let [r (/ tot two-m)] (* r r)))))))
                            0.0
                            comm-tot))))
           ;; Directed modularity: Q = (1/m) sum_c [ e_cc - gamma * (out_c * in_c) / m ]
           (let [[m out-deg in-deg]
                 (reduce-kv (fn [[tot od id] u nbrs]
                              (reduce-kv (fn [[t o i] v w]
                                           (let [wf (weight-fn w)]
                                             [(+ t wf)
                                              (update o u (fnil + 0.0) wf)
                                              (update i v (fnil + 0.0) wf)]))
                                         [tot od id]
                                         nbrs))
                            [0.0 {} {}]
                            out)]
             (if (<= m 0.0)
               0.0
               (let [comm-out (reduce-kv (fn [acc u d]
                                           (if (contains? asgn u)
                                             (update acc (get asgn u) (fnil + 0.0) d)
                                             acc))
                                         {}
                                         out-deg)
                     comm-in  (reduce-kv (fn [acc u d]
                                           (if (contains? asgn u)
                                             (update acc (get asgn u) (fnil + 0.0) d)
                                             acc))
                                         {}
                                         in-deg)
                     comm-int (reduce-kv (fn [acc u nbrs]
                                           (let [cu (get asgn u ::none)]
                                             (if (= ::none cu)
                                               acc
                                               (reduce-kv (fn [a v w]
                                                            (if (= cu (get asgn v ::other))
                                                              (update a cu (fnil + 0.0) (weight-fn w))
                                                              a))
                                                          acc
                                                          nbrs))))
                                         {}
                                         out)
                     all-cs   (into (set (keys comm-out)) (keys comm-in))]
                 (reduce (fn [q cid]
                           (let [ec  (get comm-int cid 0.0)
                                 oc  (get comm-out cid 0.0)
                                 ic  (get comm-in cid 0.0)]
                             (+ q (- (/ ec m) (* gamma (/ (* oc ic) (* m m)))))))
                         0.0
                         all-cs))))))))))

;; =============================================================================
;; Normalized Mutual Information (NMI)
;; =============================================================================

(defn- group-by-comm
  [asgn]
  (reduce-kv (fn [m u c] (update m c (fnil conj #{}) u)) {} asgn))

(defn- entropy
  [groups n]
  (let [nf (double n)]
    (reduce (fn [h members]
              (let [p (/ (double (count members)) nf)]
                (if (pos? p) (- h (* p (math/log p))) h)))
            0.0
            (vals groups))))

(defn nmi
  "Computes Normalized Mutual Information (NMI) in `[0.0, 1.0]` between two
   partitions `p1` and `p2` (either result maps or `{node comm-id}` maps).
   `1.0` indicates identical partitions (up to label permutation)."
  [p1 p2]
  (let [a1    (extract-assignments p1)
        a2    (extract-assignments p2)
        nodes (filterv #(contains? a2 %) (keys a1))
        n     (count nodes)]
    (if (zero? n)
      1.0
      (let [g1  (group-by-comm (select-keys a1 nodes))
            g2  (group-by-comm (select-keys a2 nodes))
            h1  (entropy g1 n)
            h2  (entropy g2 n)
            den (+ h1 h2)]
        (if (<= den 1e-12)
          1.0
          (let [nf    (double n)
                c1    (frequencies (map #(get a1 %) nodes))
                c2    (frequencies (map #(get a2 %) nodes))
                joint (frequencies (map (fn [u] [(get a1 u) (get a2 u)]) nodes))
                ;; Mutual information from the sparse contingency table: O(n)
                mi    (reduce-kv (fn [acc [x y] nij]
                                   (+ acc (* (/ (double nij) nf)
                                             (math/log (/ (* (double nij) nf)
                                                          (* (double (get c1 x)) (double (get c2 y))))))))
                                 0.0
                                 joint)]
            (max 0.0 (min 1.0 (/ (* 2.0 mi) den)))))))))

;; =============================================================================
;; Density & Community Density
;; =============================================================================

(defn density
  "Computes the edge density of `g` in `[0.0, 1.0]` (loopless simple edges
   divided by maximum possible edges; `0.0` when `order <= 1`)."
  [g]
  (if (csr/csr? g)
    (let [n (long (:n g))]
      (if (<= n 1)
        0.0
        (let [#?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
              #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
              e (loop [u 0 cnt 0]
                  (if (< u n)
                    (let [lo (aget out-off u)
                          hi (aget out-off (inc u))
                          c' (loop [k lo c cnt]
                               (if (< k hi)
                                 (recur (inc k) (if (= (aget out-tgt k) u) c (inc c)))
                                 c))]
                      (recur (inc u) (long c')))
                    cnt))]
          (/ (double e) (double (* n (dec n)))))))
    (let [n (model/order g)]
      (if (<= n 1)
        0.0
        (let [e     (reduce-kv (fn [acc u nbrs]
                                 (+ acc (count (dissoc nbrs u))))
                               0
                               (:out-edges g))
              max-e (* n (dec n))]
          (/ (double e) (double max-e)))))))

(defn community-density
  "Computes the internal edge density of a subset of nodes `node-set` inside `g`."
  [g node-set]
  (let [s (set node-set)
        k (count s)]
    (if (<= k 1)
      0.0
      (if (csr/csr? g)
        (let [n (long (:n g))
              #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
              #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
              #?(:clj ^bytes in-s :cljs in-s)      (csr/make-bytes n)
              idxs (reduce (fn [acc u-id]
                             (if-let [idx (csr/node->idx g u-id)]
                               (do
                                 (aset in-s (int idx) (byte 1))
                                 (conj! acc (int idx)))
                               acc))
                           (transient [])
                           s)
              idxs (persistent! idxs)
              ic   (count idxs)
              e    (loop [i 0 cnt 0]
                     (if (< i ic)
                       (let [u  (int (nth idxs i))
                             lo (aget out-off u)
                             hi (aget out-off (inc u))
                             c' (loop [j lo c cnt]
                                  (if (< j hi)
                                    (let [v (aget out-tgt j)]
                                      (if (and (not= v u) (not= (aget in-s v) 0))
                                        (recur (inc j) (inc c))
                                        (recur (inc j) c)))
                                    c))]
                         (recur (inc i) (long c')))
                       cnt))]
          (/ (double e) (double (* k (dec k)))))
        (let [e (reduce (fn [acc u]
                          (+ acc (count (filter #(and (not= % u) (contains? s %))
                                                (keys (get-in g [:out-edges u]))))))
                        0
                        s)]
          (/ (double e) (double (* k (dec k)))))))))

(defn average-community-density
  "Computes the average internal density across all communities in `partition`."
  [g partition]
  (let [groups (if (and (map? partition) (contains? partition :communities))
                 (vals (:communities partition))
                 (vals (group-by-comm (extract-assignments partition))))
        k      (count groups)]
    (if (zero? k)
      0.0
      (/ (reduce (fn [s grp] (+ s (community-density g grp))) 0.0 groups)
         (double k)))))

;; =============================================================================
;; Triangles, Clustering Coefficient & Transitivity
;; =============================================================================

(defn- csr-simple-undirected-arrays
  "Returns `[n offsets targets]` representing simple undirected adjacency with
   sorted ascending neighbor slices.
   For undirected `CSRGraph`, reuses its arrays directly (zero repacking;
   callers skip self-loops). For directed `CSRGraph`, merges sorted out + in
   slices in O(V + E) time."
  [g]
  (let [n (long (:n g))]
    (if (csr/undirected? g)
      [n (:out-offsets g) (:out-targets g)]
      (let [bi (csr/ensure-bidirectional g)
            #?(:clj ^ints o-off :cljs o-off) (:out-offsets bi)
            #?(:clj ^ints o-tgt :cljs o-tgt) (:out-targets bi)
            #?(:clj ^ints i-off :cljs i-off) (:in-offsets bi)
            #?(:clj ^ints i-tgt :cljs i-tgt) (:in-targets bi)
            #?(:clj ^ints s-off :cljs s-off) (csr/make-ints (inc n))
            ;; Pass 1: count merged unique non-self-loop neighbors per vertex
            total
            (loop [u 0 acc 0]
              (if (< u n)
                (let [hi-o (aget o-off (inc u))
                      hi-i (aget i-off (inc u))
                      deg  (loop [p (aget o-off u) q (aget i-off u) c 0]
                             (cond
                               (and (< p hi-o) (= (aget o-tgt p) u)) (recur (inc p) q c)
                               (and (< q hi-i) (= (aget i-tgt q) u)) (recur p (inc q) c)
                               (and (< p hi-o) (< q hi-i))
                               (let [vo (aget o-tgt p)
                                     vi (aget i-tgt q)]
                                 (cond
                                   (= vo vi) (recur (inc p) (inc q) (inc c))
                                   (< vo vi) (recur (inc p) q (inc c))
                                   :else     (recur p (inc q) (inc c))))
                               (< p hi-o) (recur (inc p) q (inc c))
                               (< q hi-i) (recur p (inc q) (inc c))
                               :else c))]
                  (aset s-off u (int acc))
                  (recur (inc u) (+ acc deg)))
                (do
                  (aset s-off n (int acc))
                  acc)))
            #?(:clj ^ints s-tgt :cljs s-tgt) (csr/make-ints total)]
        ;; Pass 2: fill merged sorted targets
        (loop [u 0]
          (when (< u n)
            (let [hi-o (aget o-off (inc u))
                  hi-i (aget i-off (inc u))]
              (loop [p (aget o-off u) q (aget i-off u) out (aget s-off u)]
                (cond
                  (and (< p hi-o) (= (aget o-tgt p) u)) (recur (inc p) q out)
                  (and (< q hi-i) (= (aget i-tgt q) u)) (recur p (inc q) out)
                  (and (< p hi-o) (< q hi-i))
                  (let [vo (aget o-tgt p)
                        vi (aget i-tgt q)]
                    (cond
                      (= vo vi) (do (aset s-tgt out vo) (recur (inc p) (inc q) (inc out)))
                      (< vo vi) (do (aset s-tgt out vo) (recur (inc p) q (inc out)))
                      :else     (do (aset s-tgt out vi) (recur p (inc q) (inc out)))))
                  (< p hi-o) (do (aset s-tgt out (aget o-tgt p)) (recur (inc p) q (inc out)))
                  (< q hi-i) (do (aset s-tgt out (aget i-tgt q)) (recur p (inc q) (inc out))))))
            (recur (inc u))))
        [n s-off s-tgt]))))

(defn- lower-bound-gt
  "Binary search for the smallest index in `[lo, hi)` where `tgt[idx] > x`."
  ^long [#?(:clj ^ints tgt :cljs tgt) ^long lo ^long hi ^long x]
  (loop [l lo r hi]
    (if (< l r)
      (let [mid (unsigned-bit-shift-right (+ l r) 1)]
        (if (<= (aget tgt mid) x)
          (recur (inc mid) r)
          (recur l mid)))
      l)))

(defn- csr-triangles-arr
  "Forward-oriented sorted-slice triangle counter: discovers every unique
   ordered triangle `(u < v < w)` exactly once via zero-allocation two-pointer
   merge over sorted CSR neighbor slices. Returns `int[]` of per-node counts."
  [^long n #?(:clj ^ints off :cljs off) #?(:clj ^ints tgt :cljs tgt)]
  (let [#?(:clj ^ints tris :cljs tris) (csr/make-ints n)]
    (loop [u 0]
      (when (< u n)
        (let [lo-u (aget off u)
              hi-u (aget off (inc u))
              k0   (lower-bound-gt tgt lo-u hi-u u)]
          (loop [k k0]
            (when (< k hi-u)
              (let [v    (aget tgt k)
                    hi-v (aget off (inc v))
                    j0   (lower-bound-gt tgt (aget off v) hi-v v)]
                (loop [i (inc k) j j0]
                  (when (and (< i hi-u) (< j hi-v))
                    (let [wu (aget tgt i)
                          wv (aget tgt j)]
                      (cond
                        (= wu wv)
                        (do
                          (aset tris u (int (inc (aget tris u))))
                          (aset tris v (int (inc (aget tris v))))
                          (aset tris wu (int (inc (aget tris wu))))
                          (recur (inc i) (inc j)))
                        (< wu wv) (recur (inc i) j)
                        :else     (recur i (inc j)))))))
              (recur (inc k)))))
        (recur (inc u))))
    tris))

(defn- csr-loopless-degree
  ^long [#?(:clj ^ints off :cljs off) #?(:clj ^ints tgt :cljs tgt) ^long u]
  (let [lo (aget off u)
        hi (aget off (inc u))]
    ;; Binary search for self-loop u in sorted slice
    (if (loop [l lo r (dec hi)]
          (if (> l r)
            false
            (let [mid (unsigned-bit-shift-right (+ l r) 1)
                  mv  (aget tgt mid)]
              (cond
                (= mv u) true
                (< mv u) (recur (inc mid) r)
                :else    (recur l (dec mid))))))
      (dec (- hi lo))
      (- hi lo))))

(defn- simple-adj-sets
  [g]
  (let [undir? (model/undirected? g)]
    (reduce-kv (fn [m u _]
                 (let [out-n (keys (get-in g [:out-edges u]))
                       nbrs  (if undir?
                               (set out-n)
                               (into (set out-n) (keys (get-in g [:in-edges u]))))]
                   (assoc m u (disj nbrs u))))
               {}
               (:nodes g))))

(defn triangles-per-node
  "Returns `{node triangle-count}` for every vertex in `g` (treating edges as
   simple undirected adjacency)."
  [g]
  (if (csr/csr? g)
    (let [[n off tgt] (csr-simple-undirected-arrays g)
          #?(:clj ^ints tris :cljs tris) (csr-triangles-arr n off tgt)
          ns (:nodes g)]
      (loop [i 0 m (transient {})]
        (if (< i n)
          (recur (inc i) (assoc! m (if (some? ns) (nth ns i) i) (long (aget tris i))))
          (persistent! m))))
    (let [adj (simple-adj-sets g)]
      (reduce-kv (fn [acc u nbrs]
                   (let [nv (vec nbrs)
                         k  (count nv)
                         ts (loop [i 0 cnt 0]
                              (if (>= i k)
                                cnt
                                (let [a    (nth nv i)
                                      anbr (get adj a #{})
                                      c'   (loop [j (inc i) c cnt]
                                             (if (>= j k)
                                               c
                                               (recur (inc j)
                                                      (if (contains? anbr (nth nv j)) (inc c) c))))]
                                  (recur (inc i) (long c')))))]
                     (assoc acc u ts)))
                 {}
                 adj))))

(defn count-triangles
  "Returns the total number of distinct triangles in `g`."
  [g]
  (if (csr/csr? g)
    (let [[n off tgt] (csr-simple-undirected-arrays g)
          #?(:clj ^ints tris :cljs tris) (csr-triangles-arr n off tgt)]
      (quot (loop [i 0 s 0]
              (if (< i n)
                (recur (inc i) (+ s (aget tris i)))
                s))
            3))
    (quot (reduce + 0 (vals (triangles-per-node g))) 3)))

(defn clustering-coefficient
  "Computes the local clustering coefficient of `node` in `g` (`0.0` if absent
   or degree `< 2`)."
  [g node]
  (if (csr/csr? g)
    (if-let [u (csr/node->idx g node)]
      (let [[_n #?(:clj ^ints off :cljs off) #?(:clj ^ints tgt :cljs tgt)]
            (csr-simple-undirected-arrays g)
            u    (long u)
            k    (csr-loopless-degree off tgt u)]
        (if (< k 2)
          0.0
          (let [lo-u (aget off u)
                hi-u (aget off (inc u))
                closed
                (loop [i lo-u cnt 0]
                  (if (< i hi-u)
                    (let [a (aget tgt i)]
                      (if (= a u)
                        (recur (inc i) cnt)
                        ;; Two-pointer intersect tgt[i+1..hi-u) (skipping u) with a's slice
                        (let [hi-a (aget off (inc a))
                              j0   (lower-bound-gt tgt (aget off a) hi-a a)
                              c'   (loop [p (inc i) q j0 c cnt]
                                     (cond
                                       (or (>= p hi-u) (>= q hi-a)) c
                                       (= (aget tgt p) u) (recur (inc p) q c)
                                       :else
                                       (let [vp (aget tgt p)
                                             vq (aget tgt q)]
                                         (cond
                                           (= vp vq) (recur (inc p) (inc q) (inc c))
                                           (< vp vq) (recur (inc p) q c)
                                           :else     (recur p (inc q) c)))))]
                          (recur (inc i) (long c')))))
                    cnt))]
            (/ (double (* 2 closed)) (double (* k (dec k)))))))
      0.0)
    (if-not (model/has-node? g node)
      0.0
      (let [adj  (simple-adj-sets g)
            nbrs (vec (get adj node #{}))
            k    (count nbrs)]
        (if (< k 2)
          0.0
          (let [closed (loop [i 0 cnt 0]
                         (if (>= i k)
                           cnt
                           (let [a    (nth nbrs i)
                                 anbr (get adj a #{})
                                 c'   (loop [j (inc i) c cnt]
                                        (if (>= j k)
                                          c
                                          (recur (inc j)
                                                 (if (contains? anbr (nth nbrs j)) (inc c) c))))]
                             (recur (inc i) (long c')))))]
            (/ (double (* 2 closed)) (double (* k (dec k))))))))))

(defn average-clustering-coefficient
  "Computes the mean local clustering coefficient across all nodes in `g`."
  [g]
  (if (csr/csr? g)
    (let [[n off tgt] (csr-simple-undirected-arrays g)]
      (if (zero? n)
        0.0
        (let [#?(:clj ^ints tris :cljs tris) (csr-triangles-arr n off tgt)
              sum (loop [u 0 s 0.0]
                    (if (< u n)
                      (let [k (csr-loopless-degree off tgt u)]
                        (if (< k 2)
                          (recur (inc u) s)
                          (recur (inc u)
                                 (+ s (/ (double (* 2 (aget tris u)))
                                         (double (* k (dec k))))))))
                      s))]
          (/ sum (double n)))))
    (let [adj (simple-adj-sets g)
          n   (count adj)]
      (if (zero? n)
        0.0
        (let [tris (triangles-per-node g)]
          (/ (reduce-kv (fn [sum u nbrs]
                          (let [k (count nbrs)]
                            (if (< k 2)
                              sum
                              (+ sum (/ (double (* 2 (get tris u 0)))
                                        (double (* k (dec k))))))))
                        0.0
                        adj)
             (double n)))))))

(defn transitivity
  "Computes the exact global clustering coefficient (transitivity) of `g`:
   `3 * triangles / wedges` (`0.0` if no wedges exist)."
  [g]
  (if (csr/csr? g)
    (let [[n off tgt] (csr-simple-undirected-arrays g)
          #?(:clj ^ints tris :cljs tris) (csr-triangles-arr n off tgt)
          [tri-sum wedges]
          (loop [u 0 ts 0 ws 0]
            (if (< u n)
              (let [k (csr-loopless-degree off tgt u)]
                (recur (inc u)
                       (+ ts (aget tris u))
                       (+ ws (quot (* k (dec k)) 2))))
              [ts ws]))]
      (if (zero? wedges)
        0.0
        (/ (double tri-sum) (double wedges))))
    (let [adj    (simple-adj-sets g)
          tris   (triangles-per-node g)
          wedges (reduce (fn [s nbrs]
                           (let [k (count nbrs)]
                             (+ s (quot (* k (dec k)) 2))))
                         0
                         (vals adj))]
      (if (zero? wedges)
        0.0
        (/ (double (reduce + 0 (vals tris))) (double wedges))))))

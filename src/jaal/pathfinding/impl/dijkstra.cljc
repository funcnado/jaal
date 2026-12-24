(ns ^:no-doc jaal.pathfinding.impl.dijkstra
  "Dijkstra's single-source shortest path and widest (maximum bottleneck) path
   algorithms for graphs with non-negative edge weights.

   Time complexity: O((V + E) log V). Space complexity: O(V)."
  (:require [jaal.csr :as csr]
            [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]
            [jaal.pathfinding.impl.a-star :as a-star]
            [jaal.pathfinding.path :as path]))

;; =============================================================================
;; Zero-Allocation Indexed Binary Min-Heap CSR Dijkstra
;; =============================================================================

(def ^:private pos-inf
  #?(:clj  Double/POSITIVE_INFINITY
     :cljs js/Infinity))

(defn- sift-up!
  [#?(:clj ^ints heap :cljs heap)
   #?(:clj ^ints pos :cljs pos)
   #?(:clj ^doubles dists :cljs dists)
   ^long start-i]
  (let [v  (aget heap start-i)
        dv (aget dists v)]
    (loop [idx start-i]
      (if (pos? idx)
        (let [p  (unsigned-bit-shift-right (dec idx) 1)
              pv (aget heap p)]
          (if (< dv (aget dists pv))
            (do
              (aset heap idx pv)
              (aset pos pv (int idx))
              (recur p))
            (do
              (aset heap idx v)
              (aset pos v (int idx)))))
        (do
          (aset heap 0 v)
          (aset pos v (int 0)))))))

(defn- sift-down!
  [#?(:clj ^ints heap :cljs heap)
   #?(:clj ^ints pos :cljs pos)
   #?(:clj ^doubles dists :cljs dists)
   sz start-i]
  (let [sz      (long sz)
        start-i (long start-i)
        v       (aget heap start-i)
        dv      (aget dists v)]
    (loop [idx start-i]
      (let [l (inc (* idx 2))]
        (if (< l sz)
          (let [r      (inc l)
                lv     (aget heap l)
                dl     (aget dists lv)
                best-i (if (and (< r sz) (< (aget dists (aget heap r)) dl)) r l)
                bv     (aget heap best-i)]
            (if (< (aget dists bv) dv)
              (do
                (aset heap idx bv)
                (aset pos bv (int idx))
                (recur best-i))
              (do
                (aset heap idx v)
                (aset pos v (int idx)))))
          (do
            (aset heap idx v)
            (aset pos v (int idx))))))))

(defn- csr-unweighted-shortest-path
  [g ^long si ^long ti]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^ints q-arr :cljs q-arr)     (csr/make-ints n)
        #?(:clj ^ints par :cljs par)         (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (aset par i (int -1))
        (recur (inc i))))
    (aset par si (int -2))
    (aset q-arr 0 (int si))
    (when (loop [head 0 tail 1]
            (if (< head tail)
              (let [u  (aget q-arr head)
                    lo (aget out-off u)
                    hi (aget out-off (inc u))
                    res (loop [k lo tl tail]
                          (if (< k hi)
                            (let [v (aget out-tgt k)]
                              (if (= -1 (aget par v))
                                (do
                                  (aset par v u)
                                  (if (= v ti)
                                    -1
                                    (do
                                      (aset q-arr tl v)
                                      (recur (inc k) (inc tl)))))
                                (recur (inc k) tl)))
                            tl))]
                (if (= res -1)
                  true
                  (recur (inc head) res)))
              false))
      (loop [cur ti acc ()]
        (let [id (if (some? ns) (nth ns cur) cur)
              p  (aget par cur)]
          (if (= p -2)
            (let [path-nodes (vec (conj acc id))]
              (path/make-path path-nodes (dec (count path-nodes))))
            (recur p (conj acc id))))))))

(defn- csr-weighted-shortest-path
  [g ^long si ^long ti]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off)   (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt)   (:out-targets g)
        #?(:clj ^doubles out-w :cljs out-w)    (:out-weights g)
        #?(:clj ^doubles dists :cljs dists)    (csr/make-doubles n)
        #?(:clj ^ints heap :cljs heap)         (csr/make-ints n)
        #?(:clj ^ints pos :cljs pos)           (csr/make-ints n)
        #?(:clj ^ints par :cljs par)           (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (aset dists i (double pos-inf))
        (aset pos i (int -1))
        (aset par i (int -1))
        (recur (inc i))))
    (aset dists si 0.0)
    (aset par si (int -2))
    (aset heap 0 (int si))
    (aset pos si (int 0))
    (when (loop [sz 1]
            (if (zero? sz)
              false
              (let [u   (aget heap 0)
                    sz1 (dec sz)]
                (aset pos u (int -2))
                (when (pos? sz1)
                  (aset heap 0 (aget heap sz1))
                  (sift-down! heap pos dists sz1 0))
                (if (= u ti)
                  true
                  (let [du  (aget dists u)
                        lo  (aget out-off u)
                        hi  (aget out-off (inc u))
                        sz2 (loop [k lo cur-sz sz1]
                              (if (< k hi)
                                (let [v  (aget out-tgt k)
                                      pv (aget pos v)]
                                  (if (= pv -2)
                                    (recur (inc k) cur-sz)
                                    (let [cand (+ du (aget out-w k))]
                                      (if (< cand (aget dists v))
                                        (do
                                          (aset dists v cand)
                                          (aset par v u)
                                          (if (= pv -1)
                                            (do
                                              (aset heap cur-sz v)
                                              (sift-up! heap pos dists cur-sz)
                                              (recur (inc k) (inc cur-sz)))
                                            (do
                                              (sift-up! heap pos dists pv)
                                              (recur (inc k) cur-sz))))
                                        (recur (inc k) cur-sz)))))
                                cur-sz))]
                    (recur sz2))))))
      (loop [cur ti acc ()]
        (let [id (if (some? ns) (nth ns cur) cur)
              p  (aget par cur)]
          (if (= p -2)
            (path/make-path (vec (conj acc id)) (aget dists ti))
            (recur p (conj acc id))))))))

(defn- csr-shortest-path
  [g from to]
  (let [s (csr/node->idx g from)
        t (csr/node->idx g to)]
    (when (and (some? s) (some? t))
      (if (= s t)
        (path/make-path [from] (if (csr/weighted? g) 0.0 0))
        (if (csr/weighted? g)
          (csr-weighted-shortest-path g s t)
          (csr-unweighted-shortest-path g s t))))))

(defn- csr-unweighted-sssp
  [g ^long si]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^ints q-arr :cljs q-arr)     (csr/make-ints n)
        #?(:clj ^ints dists :cljs dists)     (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (aset dists i (int -1))
        (recur (inc i))))
    (aset dists si (int 0))
    (aset q-arr 0 (int si))
    (let [cnt (loop [head 0 tail 1]
                (if (< head tail)
                  (let [u  (aget q-arr head)
                        du (inc (aget dists u))
                        lo (aget out-off u)
                        hi (aget out-off (inc u))
                        tail' (loop [k lo tl tail]
                                (if (< k hi)
                                  (let [v (aget out-tgt k)]
                                    (if (= -1 (aget dists v))
                                      (do
                                        (aset dists v (int du))
                                        (aset q-arr tl v)
                                        (recur (inc k) (inc tl)))
                                      (recur (inc k) tl)))
                                  tl))]
                    (recur (inc head) tail'))
                  tail))]
      (if (some? ns)
        (loop [i 0 m (transient {})]
          (if (< i cnt)
            (let [v (aget q-arr i)]
              (recur (inc i) (assoc! m (nth ns v) (aget dists v))))
            (persistent! m)))
        (loop [i 0 m (transient {})]
          (if (< i cnt)
            (let [v (aget q-arr i)]
              (recur (inc i) (assoc! m v (aget dists v))))
            (persistent! m)))))))

(defn- csr-weighted-sssp
  [g ^long si]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off)   (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt)   (:out-targets g)
        #?(:clj ^doubles out-w :cljs out-w)    (:out-weights g)
        #?(:clj ^doubles dists :cljs dists)    (csr/make-doubles n)
        #?(:clj ^ints heap :cljs heap)         (csr/make-ints n)
        #?(:clj ^ints pos :cljs pos)           (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (aset dists i (double pos-inf))
        (aset pos i (int -1))
        (recur (inc i))))
    (aset dists si 0.0)
    (aset heap 0 (int si))
    (aset pos si (int 0))
    (loop [sz 1]
      (when (pos? sz)
        (let [u   (aget heap 0)
              sz1 (dec sz)]
          (aset pos u (int -2))
          (when (pos? sz1)
            (aset heap 0 (aget heap sz1))
            (sift-down! heap pos dists sz1 0))
          (let [du  (aget dists u)
                lo  (aget out-off u)
                hi  (aget out-off (inc u))
                sz2 (loop [k lo cur-sz sz1]
                      (if (< k hi)
                        (let [v  (aget out-tgt k)
                              pv (aget pos v)]
                          (if (= pv -2)
                            (recur (inc k) cur-sz)
                            (let [cand (+ du (aget out-w k))]
                              (if (< cand (aget dists v))
                                (do
                                  (aset dists v cand)
                                  (if (= pv -1)
                                    (do
                                      (aset heap cur-sz v)
                                      (sift-up! heap pos dists cur-sz)
                                      (recur (inc k) (inc cur-sz)))
                                    (do
                                      (sift-up! heap pos dists pv)
                                      (recur (inc k) cur-sz))))
                                (recur (inc k) cur-sz)))))
                        cur-sz))]
            (recur sz2)))))
    (if (some? ns)
      (loop [i 0 m (transient {})]
        (if (< i n)
          (if (= -2 (aget pos i))
            (recur (inc i) (assoc! m (nth ns i) (aget dists i)))
            (recur (inc i) m))
          (persistent! m)))
      (loop [i 0 m (transient {})]
        (if (< i n)
          (if (= -2 (aget pos i))
            (recur (inc i) (assoc! m i (aget dists i)))
            (recur (inc i) m))
          (persistent! m))))))

(defn- csr-single-source-distances
  [g from]
  (if-let [s (csr/node->idx g from)]
    (if (csr/weighted? g)
      (csr-weighted-sssp g s)
      (csr-unweighted-sssp g s))
    {}))

(defn shortest-path
  "Finds the shortest path from `from` to `to` in `g` (non-negative weights).
   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [from ... to], :weight total}`, or `nil` if unreachable."
  ([g from to]
   (shortest-path g from to {}))
  ([g from to opts]
   (if (and (csr/csr? g) (empty? opts))
     (csr-shortest-path g from to)
     (let [is-csr? (csr/csr? g)]
       (when (if is-csr?
               (and (csr/has-node? g from) (csr/has-node? g to))
               (and (model/has-node? g from) (model/has-node? g to)))
         (let [zero (get opts :zero 0)]
           (if (= from to)
             (path/make-path [from] zero)
             (let [add    (get opts :add +)
                   cmp    (get opts :compare compare)
                   out    (when-not is-csr? (:out-edges g))
                   pq-cmp (fn [[d1 _] [d2 _]] (<= (cmp d1 d2) 0))]
               (loop [frontier (pq/push (pq/heap pq-cmp) [zero from])
                      dists    (transient {from zero})
                      parents  (transient {})
                      settled  (transient #{})]
                 (when-let [[[d-curr curr] rest-pq] (pq/pop frontier)]
                   (cond
                     (= curr to)
                     (path/make-path (path/reconstruct-nodes (persistent! parents) from to) d-curr)

                     (contains? settled curr)
                     (recur rest-pq dists parents settled)

                     :else
                     (let [settled' (conj! settled curr)
                           nbrs     (if is-csr? (csr/successors g curr) (get out curr {}))
                           [pq' dists' parents']
                           (reduce-kv (fn [[q-acc ds ps] nxt w]
                                        (if (contains? settled' nxt)
                                          [q-acc ds ps]
                                          (let [cand (add d-curr w)
                                                prev (get ds nxt ::inf)]
                                            (if (or (= ::inf prev) (neg? (cmp cand prev)))
                                              [(pq/push q-acc [cand nxt])
                                               (assoc! ds nxt cand)
                                               (assoc! ps nxt curr)]
                                              [q-acc ds ps]))))
                                      [rest-pq dists parents]
                                      nbrs)]
                       (recur pq' dists' parents' settled')))))))))))))

(defn implicit-shortest-path
  "Finds a shortest path in an implicit weighted graph using Dijkstra's algorithm.
   `successors-fn` returns `[next-state weight]` pairs; `goal-pred` tests goal states.
   `opts` supports `:zero`, `:add`, `:compare`, and `:key-fn`."
  ([from successors-fn goal-pred]
   (implicit-shortest-path from successors-fn goal-pred {}))
  ([from successors-fn goal-pred opts]
   (let [zero (get opts :zero 0)]
     (a-star/implicit-shortest-path from successors-fn goal-pred (fn [_] zero) opts))))

(defn single-source-distances
  "Computes shortest-path distances from `from` to all reachable nodes in `g`.
   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns a map `{node-id distance}`, or `{}` if `from` is not in `g`."
  ([g from]
   (single-source-distances g from {}))
  ([g from opts]
   (if (and (csr/csr? g) (empty? opts))
     (csr-single-source-distances g from)
     (let [is-csr? (csr/csr? g)]
       (if-not (if is-csr? (csr/has-node? g from) (model/has-node? g from))
         {}
         (let [zero   (get opts :zero 0)
               add    (get opts :add +)
               cmp    (get opts :compare compare)
               out    (when-not is-csr? (:out-edges g))
               pq-cmp (fn [[d1 _] [d2 _]] (<= (cmp d1 d2) 0))]
           (loop [frontier (pq/push (pq/heap pq-cmp) [zero from])
                  dists    (transient {from zero})
                  settled  (transient #{})]
             (if-let [[[d-curr curr] rest-pq] (pq/pop frontier)]
               (if (contains? settled curr)
                 (recur rest-pq dists settled)
                 (let [settled' (conj! settled curr)
                       nbrs     (if is-csr? (csr/successors g curr) (get out curr {}))
                       [pq' dists']
                       (reduce-kv (fn [[q-acc ds] nxt w]
                                    (if (contains? settled' nxt)
                                      [q-acc ds]
                                      (let [cand (add d-curr w)
                                            prev (get ds nxt ::inf)]
                                        (if (or (= ::inf prev) (neg? (cmp cand prev)))
                                          [(pq/push q-acc [cand nxt]) (assoc! ds nxt cand)]
                                          [q-acc ds]))))
                                  [rest-pq dists]
                                  nbrs)]
                   (recur pq' dists' settled')))
               (persistent! dists)))))))))

(defn widest-path
  "Finds the maximum-capacity (bottleneck) path from `from` to `to` in `g`,
   maximizing the minimum edge weight along the path.

   `opts` (optional map): `:compare` (default `compare`).
   Returns `{:nodes [from ... to], :weight bottleneck}`, or `nil` if unreachable.
   When `from == to` (and present in `g`), returns `{:nodes [from], :weight nil}`."
  ([g from to]
   (widest-path g from to {}))
  ([g from to opts]
   (let [g (if (csr/csr? g) (csr/to-graph g) g)]
     (when (and (model/has-node? g from) (model/has-node? g to))
       (if (= from to)
         (path/make-path [from] nil)
         (let [cmp     (get opts :compare compare)
               out     (:out-edges g)
               ;; ::inf represents unbounded initial capacity at source
               cap-cmp (fn [c1 c2]
                         (cond
                           (= c1 c2) 0
                           (= ::inf c1) 1
                           (= ::inf c2) -1
                           :else (cmp c1 c2)))
               cap-min (fn [c1 c2]
                         (if (<= (cap-cmp c1 c2) 0) c1 c2))
               pq-cmp  (fn [[c1 _] [c2 _]] (>= (cap-cmp c1 c2) 0))]
           (loop [frontier (pq/push (pq/heap pq-cmp) [::inf from])
                  caps     {from ::inf}
                  parents  {}
                  settled  #{}]
             (when-let [[[cap-u u] rest-pq] (pq/pop frontier)]
               (cond
                 (= u to)
                 (path/make-path (path/reconstruct-nodes parents from to) cap-u)

                 (contains? settled u)
                 (recur rest-pq caps parents settled)

                 :else
                 (let [settled' (conj settled u)
                       [pq' caps' parents']
                       (reduce-kv (fn [[q-acc cs ps] v w]
                                    (if (contains? settled' v)
                                      [q-acc cs ps]
                                      (let [new-cap (cap-min cap-u w)
                                            prev    (get cs v ::none)]
                                        (if (or (= ::none prev) (pos? (cap-cmp new-cap prev)))
                                          [(pq/push q-acc [new-cap v])
                                           (assoc cs v new-cap)
                                           (assoc ps v u)]
                                          [q-acc cs ps]))))
                                  [rest-pq caps parents]
                                  (get out u {}))]
                   (recur pq' caps' parents' settled')))))))))))

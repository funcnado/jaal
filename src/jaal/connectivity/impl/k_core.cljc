(ns ^:no-doc jaal.connectivity.impl.k-core
  "K-Core decomposition (Batagelj-Zaveršnik algorithm) for undirected graphs.

   Time complexity: O(V + E). Space complexity: O(V)."
  (:require [jaal.csr :as csr]
            [jaal.model :as model]
            [jaal.transform :as tx]))

(defn- ensure-undirected!
  [g fn-name]
  (when-not (if (csr/csr? g) (csr/undirected? g) (model/undirected? g))
    (throw (ex-info (str fn-name " expects an undirected graph")
                    {:kind (:kind g)}))))

(defn- csr-core-numbers-arr
  "In-place Batagelj-Zaveršnik O(V + E) array bin-sort core decomposition on
   undirected `CSRGraph`. Returns `int[]` of core numbers indexed `0..n-1`."
  [g]
  (let [n (long (:n g))
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^ints deg :cljs deg)         (csr/make-ints n)
        ;; Compute simple (loopless) degrees and max degree
        max-deg
        (loop [u 0 md 0]
          (if (< u n)
            (let [lo (aget out-off u)
                  hi (aget out-off (inc u))
                  d  (loop [k lo c 0]
                       (if (< k hi)
                         (recur (inc k) (if (= (aget out-tgt k) u) c (inc c)))
                         c))]
              (aset deg u (int d))
              (recur (inc u) (if (> d md) d md)))
            md))
        #?(:clj ^ints bin :cljs bin)   (csr/make-ints (inc max-deg))
        #?(:clj ^ints vert :cljs vert) (csr/make-ints n)
        #?(:clj ^ints pos :cljs pos)   (csr/make-ints n)]
    ;; Count degree frequencies
    (loop [v 0]
      (when (< v n)
        (let [d (aget deg v)]
          (aset bin d (int (inc (aget bin d)))))
        (recur (inc v))))
    ;; Prefix sums for bin start offsets
    (loop [d 0 start 0]
      (when (<= d max-deg)
        (let [num (aget bin d)]
          (aset bin d (int start))
          (recur (inc d) (+ start num)))))
    ;; Bucket-sort vertices into `vert` with inverse index `pos`
    (loop [v 0]
      (when (< v n)
        (let [d   (aget deg v)
              idx (aget bin d)]
          (aset pos v idx)
          (aset vert idx (int v))
          (aset bin d (int (inc idx))))
        (recur (inc v))))
    ;; Restore bin start offsets
    (loop [d max-deg]
      (when (pos? d)
        (aset bin d (aget bin (dec d)))
        (recur (dec d))))
    (when (pos? n)
      (aset bin 0 (int 0)))
    ;; Main Batagelj-Zaveršnik peeling pass
    (loop [i 0]
      (when (< i n)
        (let [v  (aget vert i)
              dv (aget deg v)
              lo (aget out-off v)
              hi (aget out-off (inc v))]
          (loop [k lo]
            (when (< k hi)
              (let [u (aget out-tgt k)]
                (when (and (not= u v) (> (aget deg u) dv))
                  (let [du (aget deg u)
                        pu (aget pos u)
                        pw (aget bin du)
                        w  (aget vert pw)]
                    (when (not= u w)
                      (aset pos u pw)
                      (aset pos w pu)
                      (aset vert pu w)
                      (aset vert pw u))
                    (aset bin du (int (inc pw)))
                    (aset deg u (int (dec du))))))
              (recur (inc k)))))
        (recur (inc i))))
    deg))

(defn- simple-degree
  [out u]
  (let [nbrs (get out u)]
    (if (contains? nbrs u)
      (dec (count nbrs))
      (count nbrs))))

(defn core-numbers
  "Computes the core number of every vertex in undirected graph `g` using
   Batagelj-Zaveršnik O(V + E) bucket peeling.

   Self-loops are ignored for neighbor degree counts.
   Returns `{node-id core-number}`. Throws if `g` is directed."
  [g]
  (ensure-undirected! g "core-numbers")
  (if (csr/csr? g)
    (let [n  (long (:n g))
          ns (:nodes g)]
      (if (zero? n)
        {}
        (let [#?(:clj ^ints cores :cljs cores) (csr-core-numbers-arr g)]
          (loop [i 0 m (transient {})]
            (if (< i n)
              (recur (inc i)
                     (assoc! m (if (some? ns) (nth ns i) i) (long (aget cores i))))
              (persistent! m))))))
    (let [nodes (keys (:nodes g))]
      (if (empty? nodes)
        {}
        (let [out     (:out-edges g)
              init-d  (reduce (fn [m u] (assoc m u (simple-degree out u))) {} nodes)
              max-deg (reduce max 0 (vals init-d))
              buckets (reduce-kv (fn [bs u d]
                                   (update bs d conj u))
                                 (vec (repeat (inc max-deg) #{}))
                                 init-d)]
          (loop [d       0
                 bs      buckets
                 degs    init-d
                 removed #{}
                 cores   {}]
            (cond
              (> d max-deg)
              cores

              (empty? (nth bs d))
              (recur (inc d) bs degs removed cores)

              :else
              (let [u        (first (nth bs d))
                    bs0      (assoc bs d (disj (nth bs d) u))
                    removed' (conj removed u)
                    cores'   (assoc cores u d)
                    [bs' degs']
                    (reduce (fn [[b-acc d-acc] v]
                              (if (or (= v u) (contains? removed' v))
                                [b-acc d-acc]
                                (let [dv (get d-acc v)]
                                  (if (> dv d)
                                    (let [dv' (dec dv)]
                                      [(-> b-acc
                                           (update dv disj v)
                                           (update dv' conj v))
                                       (assoc d-acc v dv')])
                                    [b-acc d-acc]))))
                            [bs0 degs]
                            (keys (get out u)))]
                (recur d bs' degs' removed' cores')))))))))

(defn k-core
  "Extracts the `k`-core induced subgraph of undirected graph `g`: the maximal
   subgraph in which every vertex has degree at least `k`.

   Throws if `g` is directed or `k` is not a non-negative integer."
  [g k]
  (ensure-undirected! g "k-core")
  (when-not (and (integer? k) (>= k 0))
    (throw (ex-info (str "k must be a non-negative integer, got: " (pr-str k))
                    {:k k})))
  (if (csr/csr? g)
    (let [n  (long (:n g))
          ns (:nodes g)
          #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
          #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
          #?(:clj ^doubles out-w :cljs out-w)  (:out-weights g)]
      (if (zero? n)
        (model/undirected)
        (let [#?(:clj ^ints cores :cljs cores) (csr-core-numbers-arr g)
              g0 (loop [u 0 acc (model/undirected)]
                   (if (< u n)
                     (if (>= (aget cores u) k)
                       (recur (inc u) (model/add-node acc (if (some? ns) (nth ns u) u)))
                       (recur (inc u) acc))
                     acc))]
          (loop [u 0 acc g0]
            (if (< u n)
              (if (>= (aget cores u) k)
                (let [u-id (if (some? ns) (nth ns u) u)
                      lo   (aget out-off u)
                      hi   (aget out-off (inc u))
                      acc' (loop [j lo ga acc]
                             (if (< j hi)
                               (let [v (aget out-tgt j)]
                                 (if (and (>= v u) (>= (aget cores v) k))
                                   (let [v-id (if (some? ns) (nth ns v) v)
                                         w    (if (some? out-w) (aget out-w j) 1)]
                                     (recur (inc j) (model/add-edge ga u-id v-id w)))
                                   (recur (inc j) ga)))
                               ga))]
                  (recur (inc u) acc'))
                (recur (inc u) acc))
              acc)))))
    (let [cores (core-numbers g)
          kept  (keep (fn [[u c]] (when (>= c k) u)) cores)]
      (tx/subgraph g kept))))

(defn degeneracy
  "Returns the degeneracy of undirected graph `g` (the maximum core number,
   or `0` for an empty graph)."
  [g]
  (ensure-undirected! g "degeneracy")
  (let [cores (core-numbers g)]
    (if (empty? cores)
      0
      (reduce max 0 (vals cores)))))

(defn shell-decomposition
  "Groups vertices of undirected graph `g` by their exact core number (k-shells).
   Returns `{k #{node-ids...}}`."
  [g]
  (ensure-undirected! g "shell-decomposition")
  (reduce-kv (fn [acc u k]
               (update acc k (fnil conj #{}) u))
             {}
             (core-numbers g)))

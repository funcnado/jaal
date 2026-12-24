(ns jaal.flow.min-cut
  "Minimum Cut algorithms:
   - `s-t-min-cut`: s-t min-cut via Max-Flow Min-Cut theorem
   - `stoer-wagner`: Deterministic global min-cut on undirected graphs (O(V * E log V))
   - `karger-stein`: Randomized global min-cut on undirected graphs (O(V^2 log^3 V))
   - `gomory-hu-tree` & `min-cut-query`: All-pairs min-cuts via Gusfield's algorithm"
  (:require [clojure.math :as math]
            [jaal.csr :as csr]
            [jaal.flow.impl.max-flow :as max-flow]
            [jaal.internal.pairing-heap :as pq]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]
            [jaal.traversal :as traversal]))

(defn- ensure-undirected!
  [g fn-name]
  (when-not (if (csr/csr? g) (csr/undirected? g) (model/undirected? g))
    (throw (ex-info (str fn-name " expects an undirected graph")
                    {:kind (:kind g)}))))

;; =============================================================================
;; s-t Minimum Cut
;; =============================================================================

(defn s-t-min-cut
  "Computes the minimum s-t cut separating `source` from `sink` in `g`.
   Accepts the same `opts` as `jaal.flow/max-flow`.
   Returns `{:cut-value val, :source-side #{...}, :sink-side #{...}}`."
  ([g source sink]
   (s-t-min-cut g source sink {}))
  ([g source sink opts]
   (max-flow/extract-min-cut (max-flow/max-flow g source sink opts))))

;; =============================================================================
;; Stoer-Wagner Global Minimum Cut
;; =============================================================================

(defn- init-undirected-weights
  "Extracts loopless symmetric weight map `{u {v w}}`."
  [g]
  (if (csr/csr? g)
    (let [n  (long (:n g))
          ns (:nodes g)
          #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
          #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
          #?(:clj ^doubles out-w :cljs out-w)  (:out-weights g)]
      (loop [u 0 acc {}]
        (if (< u n)
          (let [lo  (aget out-off u)
                hi  (aget out-off (inc u))
                nbr (loop [k lo m (transient {})]
                      (if (< k hi)
                        (let [v (aget out-tgt k)]
                          (if (= u v)
                            (recur (inc k) m)
                            (let [v-id (if (some? ns) (nth ns v) v)
                                  w    (if (some? out-w) (aget out-w k) 1)]
                              (recur (inc k) (assoc! m v-id w)))))
                        (persistent! m)))]
            (recur (inc u) (if (seq nbr) (assoc acc (if (some? ns) (nth ns u) u) nbr) acc)))
          acc)))
    (reduce-kv (fn [acc u nbrs]
                 (let [clean (dissoc nbrs u)]
                   (if (seq clean) (assoc acc u clean) acc)))
               {}
               (:out-edges g))))

(defn- contract-in-adj
  "Contracts supernode `t` into `s` in symmetric adjacency map `adj`."
  [adj s t]
  (let [t-nbrs (dissoc (get adj t {}) s)
        adj1   (dissoc adj t)
        ;; Redirect all edges incident to t -> s (summing weights)
        adj2   (reduce-kv (fn [a nb w]
                            (let [nb-m  (dissoc (get a nb {}) t)
                                  nb-m' (update nb-m s (fnil + 0) w)]
                              (assoc a nb nb-m')))
                          adj1
                          t-nbrs)
        s-m    (dissoc (get adj2 s {}) t)
        s-m'   (reduce-kv (fn [m nb w] (update m nb (fnil + 0) w)) s-m t-nbrs)]
    (if (seq s-m')
      (assoc adj2 s s-m')
      (dissoc adj2 s))))

(defn- min-cut-phase
  "Runs one Stoer-Wagner Maximum Adjacency Search phase over `active` supernodes.
   Returns `{:s prev-last, :t last-added, :cut-weight weight-of-last}`."
  [adj active]
  (let [start  (first active)
        k      (count active)
        max-pq (fn [[w1 _] [w2 _]] (>= (compare w1 w2) 0))
        init-w (reduce (fn [m u]
                         (if (= u start) m (assoc m u (get-in adj [start u] 0))))
                       {}
                       active)
        init-h (reduce-kv (fn [h u w] (pq/push h [w u])) (pq/heap max-pq) init-w)]
    (loop [added #{start}
           prev  start
           last-u start
           last-w 0
           ws    init-w
           heap  init-h]
      (if (= (count added) k)
        {:s prev :t last-u :cut-weight last-w}
        ;; Pop highest-weight node not yet in `added`
        (let [[w u rest-h]
              (loop [h heap]
                (let [[[cw cu] h'] (pq/pop h)]
                  (if (or (contains? added cu) (not= cw (get ws cu)))
                    (recur h')
                    [cw cu h'])))
              added'   (conj added u)
              [ws' h'] (reduce-kv (fn [[wm hm] nb ew]
                                    (if (or (contains? added' nb) (not (contains? active nb)))
                                      [wm hm]
                                      (let [nw (+ (get wm nb 0) ew)]
                                        [(assoc wm nb nw) (pq/push hm [nw nb])])))
                                  [ws rest-h]
                                  (get adj u {}))]
          (recur added' last-u u w ws' h'))))))

(defn- csr-stoer-wagner-dense
  "Primitive-array O(V^3) Stoer-Wagner global min-cut on an undirected `CSRGraph`
   (used for `n <= 512`, avoiding all persistent map churn)."
  [g]
  (let [n    (long (:n g))
        ns   (:nodes g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^doubles out-w :cljs out-w)  (:out-weights g)
        unw? (nil? out-w)
        #?(:clj ^doubles wmat :cljs wmat)    (csr/make-doubles (* n n))
        #?(:clj ^doubles keyw :cljs keyw)    (csr/make-doubles n)
        #?(:clj ^bytes added :cljs added)    (csr/make-bytes n)
        #?(:clj ^bytes merged :cljs merged)  (csr/make-bytes n)
        #?(:clj ^ints nxt-m :cljs nxt-m)     (csr/make-ints n)
        #?(:clj ^ints tail-m :cljs tail-m)   (csr/make-ints n)]
    ;; Initialize singleton supernode linked lists and weight matrix
    (loop [u 0]
      (when (< u n)
        (aset nxt-m u (int -1))
        (aset tail-m u (int u))
        (let [lo   (aget out-off u)
              hi   (aget out-off (inc u))
              row  (* u n)]
          (loop [k lo]
            (when (< k hi)
              (let [v (aget out-tgt k)]
                (when (not= u v)
                  (aset wmat (+ row v) (if unw? 1.0 (aget out-w k)))))
              (recur (inc k)))))
        (recur (inc u))))
    (let [inf #?(:clj Double/POSITIVE_INFINITY :cljs js/Infinity)
          [best-val best-m]
          (loop [rem-n  n
                 best-v inf
                 best-m nil]
            (if (<= rem-n 1)
              [best-v best-m]
              (do
                ;; Reset phase arrays
                (loop [i 0]
                  (when (< i n)
                    (aset added i (byte 0))
                    (aset keyw i 0.0)
                    (recur (inc i))))
                ;; Maximum Adjacency Search phase
                (let [[s t cut-w]
                      (loop [step 0 prev -1 last-u -1 last-w 0.0]
                        (if (= step rem-n)
                          [prev last-u last-w]
                          ;; Pick unmerged, unadded vertex with maximum keyw
                          (let [u (loop [i 0 best-i -1 best-k -1.0]
                                    (if (< i n)
                                      (if (and (zero? (aget merged i))
                                               (zero? (aget added i)))
                                        (let [ki (aget keyw i)]
                                          (if (or (= best-i -1) (> ki best-k))
                                            (recur (inc i) i ki)
                                            (recur (inc i) best-i best-k)))
                                        (recur (inc i) best-i best-k))
                                      best-i))
                                wu (aget keyw u)]
                            (aset added u (byte 1))
                            (let [row (* u n)]
                              (loop [v 0]
                                (when (< v n)
                                  (when (and (zero? (aget merged v))
                                             (zero? (aget added v)))
                                    (aset keyw v (+ (aget keyw v) (aget wmat (+ row v)))))
                                  (recur (inc v)))))
                            (recur (inc step) last-u u wu))))
                      better? (< cut-w best-v)
                      best-v' (if better? cut-w best-v)
                      best-m' (if better?
                                ;; Snapshot supernode t's member indices
                                (loop [cur t acc (transient [])]
                                  (if (= cur -1)
                                    (persistent! acc)
                                    (recur (aget nxt-m cur) (conj! acc cur))))
                                best-m)]
                  (if (zero? best-v')
                    [best-v' best-m']
                    (do
                      ;; Contract t into s
                      (aset merged t (byte 1))
                      (let [row-s (* s n)
                            row-t (* t n)]
                        (loop [v 0]
                          (when (< v n)
                            (when (and (zero? (aget merged v)) (not= v s))
                              (let [nw (+ (aget wmat (+ row-s v))
                                          (aget wmat (+ row-t v)))]
                                (aset wmat (+ row-s v) nw)
                                (aset wmat (+ (* v n) s) nw)))
                            (recur (inc v)))))
                      ;; Splice t's member list onto s's tail
                      (aset nxt-m (aget tail-m s) (int t))
                      (aset tail-m s (aget tail-m t))
                      (recur (dec rem-n) best-v' best-m')))))))
          sink-side   (loop [i 0 c (count best-m) s (transient #{})]
                        (if (< i c)
                          (let [idx (nth best-m i)]
                            (recur (inc i) c (conj! s (if (some? ns) (nth ns idx) idx))))
                          (persistent! s)))
          source-side (loop [i 0 s (transient #{})]
                        (if (< i n)
                          (let [id (if (some? ns) (nth ns i) i)]
                            (recur (inc i) (if (contains? sink-side id) s (conj! s id))))
                          (persistent! s)))]
      {:cut-value   (if unw? (long best-val) best-val)
       :source-side source-side
       :sink-side   sink-side})))

(defn stoer-wagner
  "Computes the deterministic global minimum cut of undirected weighted graph `g`
   using the Stoer-Wagner algorithm.

   Returns `{:cut-value val, :source-side #{...}, :sink-side #{...}}`.
   For graphs with fewer than 2 nodes, returns `{:cut-value 0, :source-side #{...}, :sink-side #{}}`.
   Throws if `g` is directed."
  [g]
  (ensure-undirected! g "stoer-wagner")
  (let [is-csr? (csr/csr? g)
        n       (if is-csr? (long (:n g)) (count (:nodes g)))]
    (cond
      (< n 2)
      {:cut-value   0
       :source-side (set (if is-csr? (csr/nodes g) (keys (:nodes g))))
       :sink-side   #{}}

      (and is-csr? (<= n 512))
      (csr-stoer-wagner-dense g)

      :else
      (let [nodes   (vec (if is-csr? (csr/nodes g) (keys (:nodes g))))
            all-set (set nodes)]
        (loop [adj    (init-undirected-weights g)
               active all-set
               groups (reduce (fn [m u] (assoc m u #{u})) {} nodes)
               best   nil]
          (if (<= (count active) 1)
            best
            (let [{:keys [s t cut-weight]} (min-cut-phase adj active)
                  t-group (get groups t)
                  best'   (if (or (nil? best) (< cut-weight (:cut-value best)))
                            {:cut-value   cut-weight
                             :source-side (reduce disj all-set t-group)
                             :sink-side   t-group}
                            best)]
              (if (zero? (:cut-value best'))
                best'
                (recur (contract-in-adj adj s t)
                       (disj active t)
                       (-> groups
                           (update s into t-group)
                           (dissoc t))
                       best')))))))))

;; =============================================================================
;; Karger-Stein Randomized Global Minimum Cut
;; =============================================================================

(defn- extract-weighted-edges
  [adj]
  (loop [entries (seq adj)
         seen    #{}
         acc     (transient [])
         total-w 0.0]
    (if-let [[u nbrs] (first entries)]
      (let [[seen' acc' tw']
            (reduce-kv (fn [[s a tw] v w]
                         (let [pair (hash-set u v)]
                           (if (or (= u v) (contains? s pair) (<= w 0))
                             [s a tw]
                             [(conj s pair) (conj! a [u v w]) (+ tw (double w))])))
                       [seen acc total-w]
                       nbrs)]
        (recur (rest entries) seen' acc' tw'))
      [(persistent! acc) total-w])))

(defn- pick-weighted-edge
  [edges total-w rng-state]
  (let [[r st'] (if (some? rng-state)
                  (rng/next-double rng-state)
                  [(rand) nil])
        target  (* r total-w)]
    (loop [i   0
           acc 0.0]
      (let [[u v w] (nth edges i)
            acc'    (+ acc (double w))]
        (if (or (>= acc' target) (= i (dec (count edges))))
          [[u v] st']
          (recur (inc i) acc'))))))

(defn- contract-until
  [adj active groups target-n rng-state]
  (loop [a   adj
         act active
         grp groups
         st  rng-state]
    (if (<= (count act) target-n)
      [a act grp st]
      (let [[edges total-w] (extract-weighted-edges a)]
        (if (empty? edges)
          ;; Disconnected -> 0-weight cut already exists
          [a act grp st]
          (let [[[u v] st'] (pick-weighted-edge edges total-w st)]
            (recur (contract-in-adj a u v)
                   (disj act v)
                   (-> grp (update u into (get grp v)) (dissoc v))
                   st')))))))

(defn- cut-from-contracted
  [adj active groups all-set]
  (let [u       (first active)
        u-group (get groups u)
        cut-w   (reduce + 0 (vals (get adj u {})))]
    {:cut-value   cut-w
     :source-side u-group
     :sink-side   (reduce disj all-set u-group)}))

(defn- fast-min-cut
  [adj active groups all-set rng-state]
  (let [n (count active)]
    (cond
      (empty? adj)
      [(cut-from-contracted adj active groups all-set) rng-state]

      (<= n 6)
      (let [[a' act' grp' st'] (contract-until adj active groups 2 rng-state)]
        [(cut-from-contracted a' act' grp' all-set) st'])

      :else
      (let [t               (inc (long (math/ceil (/ (double n) (math/sqrt 2.0)))))
            [a1 act1 g1 s1] (contract-until adj active groups t rng-state)]
        (if (or (empty? a1) (>= (count act1) n))
          [(cut-from-contracted a1 act1 g1 all-set) s1]
          (let [[c1 s2]         (fast-min-cut a1 act1 g1 all-set s1)
                [a2 act2 g2 s3] (contract-until adj active groups t s2)
                [c2 s4]         (if (or (empty? a2) (>= (count act2) n))
                                  [(cut-from-contracted a2 act2 g2 all-set) s3]
                                  (fast-min-cut a2 act2 g2 all-set s3))]
            [(if (<= (:cut-value c1) (:cut-value c2)) c1 c2) s4]))))))

(defn karger-stein
  "Estimates the global minimum cut of undirected weighted graph `g` using the
   randomized Karger-Stein recursive contraction algorithm.

   `opts` (optional map):
   - `:trials` — number of independent runs (default `(max 2 (long (math/ceil (math/log (max 2 n)))))`)
   - `:seed`   — optional integer seed for deterministic sampling

   Returns `{:cut-value val, :source-side #{...}, :sink-side #{...}}`.
   Throws if `g` is directed."
  ([g]
   (karger-stein g {}))
  ([g opts]
   (ensure-undirected! g "karger-stein")
   (let [nodes (vec (if (csr/csr? g) (csr/nodes g) (keys (:nodes g))))
         n     (count nodes)]
     (if (< n 2)
       {:cut-value 0 :source-side (set nodes) :sink-side #{}}
       (let [all-set (set nodes)
             adj0    (init-undirected-weights g)
             groups0 (reduce (fn [m u] (assoc m u #{u})) {} nodes)
             trials  (get opts :trials (max 2 (long (math/ceil (math/log (double n))))))
             _       (when-not (and (integer? trials) (pos? trials))
                       (throw (ex-info (str "Expected positive integer :trials, got: " (pr-str trials))
                                       {:trials trials})))
             init-st (when (some? (:seed opts)) (rng/create (:seed opts)))]
         (loop [i    0
                best nil
                st   init-st]
           (if (>= i trials)
             best
             (let [[cand st'] (fast-min-cut adj0 all-set groups0 all-set st)
                   best'      (if (or (nil? best) (< (:cut-value cand) (:cut-value best)))
                                cand
                                best)]
               (if (zero? (:cut-value best'))
                 best'
                 (recur (inc i) best' st'))))))))))

;; =============================================================================
;; Gomory-Hu Tree (Gusfield's Algorithm)
;; =============================================================================

(defn gomory-hu-tree
  "Constructs a Gomory-Hu cut tree of undirected weighted graph `g` using
   Gusfield's algorithm (V - 1 s-t max-flow calls).

   The returned undirected `Graph` is a tree on the same vertices such that for
   every pair `(u, v)`, the minimum edge weight on the unique path between `u`
   and `v` equals the exact `u-v` minimum cut value in `g`.

   Throws if `g` is directed."
  [g]
  (ensure-undirected! g "gomory-hu-tree")
  (let [is-csr? (csr/csr? g)
        nodes   (vec (if is-csr? (csr/nodes g) (keys (:nodes g))))
        n       (count nodes)
        base    (if is-csr?
                  (reduce model/add-node (model/undirected) nodes)
                  (reduce-kv model/add-node (model/undirected) (:nodes g)))]
    (if (< n 2)
      base
      (let [par0 (reduce (fn [m i] (assoc m i 0)) {} (range 1 n))]
        (loop [s    1
               par  par0
               tree base]
          (if (>= s n)
            tree
            (let [t-idx  (get par s)
                  u      (nth nodes s)
                  v      (nth nodes t-idx)
                  {:keys [cut-value source-side]} (s-t-min-cut g u v {:algorithm :dinic})
                  tree'  (model/add-edge tree u v cut-value)
                  par'   (reduce (fn [p i]
                                   (if (and (= (get p i) t-idx)
                                            (contains? source-side (nth nodes i)))
                                     (assoc p i s)
                                     p))
                                 par
                                 (range (inc s) n))]
              (recur (inc s) par' tree'))))))))

(defn min-cut-query
  "Queries the minimum cut value between `u` and `v` from a `gomory-hu-tree`
   by taking the minimum edge weight along the unique tree path.
   Returns `nil` if `u == v` or either node is not present in `tree`."
  [tree u v]
  (let [is-csr? (csr/csr? tree)]
    (when (and (not= u v)
               (if is-csr? (csr/has-node? tree u) (model/has-node? tree u))
               (if is-csr? (csr/has-node? tree v) (model/has-node? tree v)))
      (when-let [nodes (traversal/find-path tree u v)]
        (reduce min (map (fn [[a b]]
                           (if is-csr? (csr/edge-weight tree a b) (model/edge-data tree a b)))
                         (partition 2 1 nodes)))))))

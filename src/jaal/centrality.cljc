(ns jaal.centrality
  "Graph centrality algorithms:
   - `degree` & `degree-total`
   - `closeness` (with optional Wasserman-Faust correction `:wf-improved?`)
   - `harmonic`
   - `betweenness` & `edge-betweenness` (Brandes' algorithm)
   - `pagerank` & `personalized-pagerank` (dangling-node aware power iteration)
   - `hits` (Kleinberg's Hubs & Authorities)
   - `eigenvector`, `katz`, and `alpha` (Bonacich) centrality"
  (:require [clojure.math :as math]
            [jaal.csr :as csr]
            [jaal.model :as model]
            [jaal.pathfinding.brandes :as brandes]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]))

;; =============================================================================
;; Degree Centrality
;; =============================================================================

(defn degree
  "Computes degree centrality for every node in `g`.

   `opts` (optional map):
   - `:mode`        — `:total` (default), `:out`, or `:in`
   - `:normalized?` — divide by `n - 1` (default `true`; returns `0.0` when `n <= 1`)

   Time complexity: O(V)."
  ([g] (degree g {}))
  ([g opts]
   (let [mode  (get opts :mode :total)
         norm? (get opts :normalized? true)
         _     (when-not (contains? #{:total :out :in} mode)
                 (throw (ex-info (str "Expected :mode :total, :out, or :in, got: " (pr-str mode))
                                 {:mode mode})))]
     (if (csr/csr? g)
       (let [n      (:n g)
             undir? (csr/undirected? g)
             bi     (if (or undir? (= mode :out)) g (csr/ensure-bidirectional g))
             ns     (:nodes bi)
             denom  (if norm? (double (dec n)) 1.0)]
         (if (and norm? (<= n 1))
           (zipmap (csr/nodes bi) (repeat 0.0))
           (loop [i 0 m (transient {})]
             (if (< i n)
               (let [id  (if (some? ns) (nth ns i) i)
                     cnt (cond
                           (or undir? (= mode :out)) (csr/out-degree-idx bi i)
                           (= mode :in)              (csr/in-degree-idx bi i)
                           :else                     (+ (csr/in-degree-idx bi i) (csr/out-degree-idx bi i)))]
                 (recur (inc i) (assoc! m id (/ (double cnt) denom))))
               (persistent! m)))))
       (let [nodes  (keys (:nodes g))
             n      (count nodes)
             undir? (model/undirected? g)
             denom  (if norm? (double (dec n)) 1.0)]
         (if (and norm? (<= n 1))
           (zipmap nodes (repeat 0.0))
           (reduce (fn [acc u]
                     (let [cnt (cond
                                 (or undir? (= mode :out)) (model/out-degree g u)
                                 (= mode :in)              (model/in-degree g u)
                                 :else                     (+ (model/in-degree g u) (model/out-degree g u)))]
                       (assoc acc u (/ (double cnt) denom))))
                   {}
                   nodes)))))))

(defn degree-total
  "Convenience alias for `(degree g {:mode :total})`."
  [g]
  (degree g {:mode :total}))

;; =============================================================================
;; Closeness & Harmonic Centrality
;; =============================================================================

(defn closeness
  "Computes closeness centrality for all nodes in `g`:
   `C(v) = (n - 1) / sum_{u != v} d(v, u)`.

   `opts` (optional map):
   - `:wf-improved?` — apply Wasserman-Faust correction on disconnected graphs
                       (default `false`, where unreachable nodes yield `0.0`)
   - `:zero`, `:add`, `:compare`, `:to-float` — custom weight algebra

   Time complexity: O(V * (V + E) log V)."
  ([g] (closeness g {}))
  ([g opts]
   (let [nodes    (if (csr/csr? g) (csr/nodes g) (keys (:nodes g)))
         n        (if (csr/csr? g) (:n g) (count nodes))
         to-float (get opts :to-float double)
         wf?      (boolean (get opts :wf-improved? false))]
     (if (<= n 1)
       (zipmap nodes (repeat 0.0))
       (reduce (fn [acc u]
                 (let [dists     (dijkstra/single-source-distances g u opts)
                       reachable (count dists)
                       total-d   (reduce-kv (fn [s v d]
                                              (if (= v u) s (+ s (to-float d))))
                                            0.0
                                            dists)
                       score     (cond
                                   (or (<= reachable 1)
                                       (<= total-d 0.0)
                                       (and (< reachable n) (not wf?)))
                                   0.0

                                   (< reachable n)
                                   (* (/ (double (dec reachable)) total-d)
                                      (/ (double (dec reachable)) (double (dec n))))

                                   :else
                                   (/ (double (dec n)) total-d))]
                   (assoc acc u score)))
               {}
               nodes)))))

(defn harmonic
  "Computes harmonic centrality for all nodes in `g`:
   `H(v) = sum_{u != v, d(v,u) > 0} (1 / d(v, u)) / (n - 1)`.
   Naturally well-defined for disconnected graphs.

   `opts`: `:zero`, `:add`, `:compare`, `:to-float`.
   Time complexity: O(V * (V + E) log V)."
  ([g] (harmonic g {}))
  ([g opts]
   (let [nodes    (if (csr/csr? g) (csr/nodes g) (keys (:nodes g)))
         n        (if (csr/csr? g) (:n g) (count nodes))
         to-float (get opts :to-float double)]
     (if (<= n 1)
       (zipmap nodes (repeat 0.0))
       (let [denom (double (dec n))]
         (reduce (fn [acc u]
                   (let [dists (dijkstra/single-source-distances g u opts)
                         sum-r (reduce-kv (fn [s v d]
                                            (if (= v u)
                                              s
                                              (let [df (to-float d)]
                                                (if (pos? df) (+ s (/ 1.0 df)) s))))
                                          0.0
                                          dists)]
                     (assoc acc u (/ sum-r denom))))
                 {}
                 nodes))))))

;; =============================================================================
;; Betweenness Centrality (Node & Edge via Brandes)
;; =============================================================================

(defn betweenness
  "Computes shortest-path betweenness centrality for all nodes in `g` using
   Brandes' algorithm.

   `opts` (optional map):
   - `:normalized?` — divide by `(n-1)*(n-2)/2` (undirected) or `(n-1)*(n-2)`
                      (directed); default `false`
   - `:zero`, `:add`, `:compare` — custom weight algebra

   Time complexity: O(V * (V + E) log V)."
  ([g] (betweenness g {}))
  ([g opts]
   (let [g      (if (csr/csr? g) (csr/to-graph g) g)
         nodes  (keys (:nodes g))
         n      (count nodes)
         undir? (model/undirected? g)
         norm?  (boolean (get opts :normalized? false))
         raw    (reduce (fn [acc s]
                          (let [disc (brandes/discovery g s opts)
                                deps (dissoc (brandes/accumulate-node-dependencies disc) s)]
                            (reduce-kv (fn [m v d] (update m v + d)) acc deps)))
                        (zipmap nodes (repeat 0.0))
                        nodes)
         scale  (cond
                  (and norm? (> n 2))
                  (/ 1.0 (double (* (dec n) (- n 2))))

                  norm?
                  0.0

                  undir?
                  0.5

                  :else
                  1.0)]
     ;; Note: for undirected normalized, raw counts each pair twice AND
     ;; normalizing divides undirected betweenness by (n-1)(n-2)/2, so
     ;; raw * 0.5 / ((n-1)(n-2)/2) == raw / ((n-1)(n-2))!
     (reduce-kv (fn [m u v] (assoc m u (* v scale))) {} raw))))

(defn edge-betweenness
  "Computes shortest-path edge betweenness centrality using Brandes' algorithm.

   Returns `{edge-key score}` where `edge-key` is `[u v]` for directed graphs
   and `(hash-set u v)` for undirected graphs.
   `opts`: `:normalized?` (default `false`), `:zero`, `:add`, `:compare`."
  ([g] (edge-betweenness g {}))
  ([g opts]
   (let [g      (if (csr/csr? g) (csr/to-graph g) g)
         nodes  (keys (:nodes g))
         n      (count nodes)
         dir?   (model/directed? g)
         norm?  (boolean (get opts :normalized? false))
         init-e (if dir?
                  (into {} (for [[u nbrs] (:out-edges g) v (keys nbrs)] [[u v] 0.0]))
                  (into {} (for [[u nbrs] (:out-edges g) v (keys nbrs)] [(hash-set u v) 0.0])))
         raw    (reduce (fn [acc s]
                          (let [disc  (brandes/discovery g s opts)
                                edeps (brandes/accumulate-edge-dependencies disc dir?)]
                            (reduce-kv (fn [m ek d] (update m ek (fnil + 0.0) d)) acc edeps)))
                        init-e
                        nodes)
         scale  (cond
                  (and norm? (> n 1))
                  (/ 1.0 (double (* n (dec n))))

                  norm?
                  0.0

                  (not dir?)
                  0.5

                  :else
                  1.0)]
     (reduce-kv (fn [m ek v] (assoc m ek (* v scale))) {} raw))))

;; =============================================================================
;; Portable Dense CSR Helpers (Zero-Allocation Spectral / Power-Iteration Core)
;; =============================================================================

(defn- graph->in-csr
  "Packs `Graph` `g` into dense node indices `0..n-1`, incoming-edge CSR arrays
   `in-offsets` (`n+1`) / `in-srcs` (`m`), and `out-degs` (`n`).
   When `g` is already a `CSRGraph`, reuses its arrays with zero repacking."
  [g]
  (if (csr/csr? g)
    (let [bi     (csr/ensure-bidirectional g)
          n      (long (:n bi))
          #?(:clj ^ints out-off :cljs out-off) (:out-offsets bi)
          #?(:clj ^ints o-degs :cljs o-degs)   (csr/make-ints n)]
      (loop [i 0]
        (when (< i n)
          (aset o-degs i (int (- (aget out-off (inc i)) (aget out-off i))))
          (recur (inc i))))
      {:nodes      (:nodes bi)
       :n          n
       :node->idx  (:node->idx bi)
       :in-offsets (:in-offsets bi)
       :in-srcs    (:in-targets bi)
       :out-degs   o-degs})
    (let [nodes     (vec (keys (:nodes g)))
          n         (count nodes)
          out-edges (:out-edges g)
          in-edges  (:in-edges g)
          node->idx (loop [i 0 m (transient {})]
                      (if (< i n)
                        (recur (inc i) (assoc! m (nth nodes i) i))
                        (persistent! m)))
          #?(:clj ^ints in-offsets :cljs in-offsets) (csr/make-ints (inc n))
          #?(:clj ^ints out-degs :cljs out-degs)     (csr/make-ints n)
          total-in  (loop [i 0 off 0]
                      (if (< i n)
                        (let [u    (nth nodes i)
                              in-m (get in-edges u)
                              od   (count (get out-edges u))
                              id   (count in-m)]
                          (aset out-degs i (int od))
                          (aset in-offsets i (int off))
                          (recur (inc i) (+ off id)))
                        (do
                          (aset in-offsets n (int off))
                          off)))
          #?(:clj ^ints in-srcs :cljs in-srcs) (csr/make-ints total-in)]
      (loop [i 0]
        (when (< i n)
          (let [u    (nth nodes i)
                in-m (get in-edges u)]
            (when (seq in-m)
              (reduce-kv (fn [pos v _]
                           (aset in-srcs (int pos) (int (get node->idx v)))
                           (inc (int pos)))
                         (aget in-offsets i)
                         in-m)))
          (recur (inc i))))
      {:nodes      nodes
       :n          n
       :node->idx  node->idx
       :in-offsets in-offsets
       :in-srcs    in-srcs
       :out-degs   out-degs})))

(defn- graph->out-csr
  "Returns `{:out-offsets :out-dsts}` aligned with `nodes` / `node->idx`."
  [g nodes node->idx]
  (if (csr/csr? g)
    {:out-offsets (:out-offsets g)
     :out-dsts    (:out-targets g)}
    (let [n         (count nodes)
          out-edges (:out-edges g)
          #?(:clj ^ints out-offsets :cljs out-offsets) (csr/make-ints (inc n))
          total-out (loop [i 0 off 0]
                      (if (< i n)
                        (let [od (count (get out-edges (nth nodes i)))]
                          (aset out-offsets i (int off))
                          (recur (inc i) (+ off od)))
                        (do
                          (aset out-offsets n (int off))
                          off)))
          #?(:clj ^ints out-dsts :cljs out-dsts) (csr/make-ints total-out)]
      (loop [i 0]
        (when (< i n)
          (let [out-m (get out-edges (nth nodes i))]
            (when (seq out-m)
              (reduce-kv (fn [pos v _]
                           (aset out-dsts (int pos) (int (get node->idx v)))
                           (inc (int pos)))
                         (aget out-offsets i)
                         out-m)))
          (recur (inc i))))
      {:out-offsets out-offsets
       :out-dsts    out-dsts})))

(defn- doubles->node-map
  [nodes ^long n #?(:clj ^doubles arr :cljs arr)]
  (if (some? nodes)
    (loop [i 0 m (transient {})]
      (if (< i n)
        (recur (inc i) (assoc! m (nth nodes i) (aget arr i)))
        (persistent! m)))
    (loop [i 0 m (transient {})]
      (if (< i n)
        (recur (inc i) (assoc! m i (aget arr i)))
        (persistent! m)))))

(defn- l2-normalize-array!
  [#?(:clj ^doubles arr :cljs arr) n]
  (let [norm-sq (loop [i 0 acc 0.0]
                  (if (< i n)
                    (let [v (aget arr i)]
                      (recur (inc i) (+ acc (* v v))))
                    acc))
        norm    (math/sqrt norm-sq)]
    (when (pos? norm)
      (let [inv (/ 1.0 norm)]
        (loop [i 0]
          (when (< i n)
            (aset arr i (* (aget arr i) inv))
            (recur (inc i)))))))
  arr)

;; =============================================================================
;; PageRank & Personalized PageRank
;; =============================================================================

(defn- lookup-node-idx
  [node->idx ^long n k]
  (if (some? node->idx)
    (get node->idx k)
    (when (and (integer? k) (<= 0 k) (< k n))
      (long k))))

(defn- build-personalization-array
  "Validates and normalizes `pers-map` (`{node weight}`) into a `double[]`
   of length `n` summing to `1.0`. Throws `ex-info` on invalid weights or
   non-positive total weight over nodes present in `g`."
  [pers-map node->idx ^long n]
  (when-not (map? pers-map)
    (throw (ex-info (str "Expected :personalization to be a map of {node weight}, got: "
                         (pr-str pers-map))
                    {:personalization pers-map})))
  (let [#?(:clj ^doubles arr :cljs arr) (csr/make-doubles n)
        total (reduce-kv
               (fn [acc k w]
                 (when-not (and (number? w) (>= (double w) 0.0))
                   (throw (ex-info (str "Expected non-negative numeric personalization weight for "
                                        (pr-str k) ", got: " (pr-str w))
                                   {:node k :weight w})))
                 (if-let [idx (lookup-node-idx node->idx n k)]
                   (let [wd (double w)]
                     (aset arr (int idx) (+ (aget arr (int idx)) wd))
                     (+ (double acc) wd))
                   acc))
               0.0
               pers-map)]
    (when-not (pos? total)
      (throw (ex-info "Personalization weights over graph nodes must sum to a positive number"
                      {:personalization pers-map})))
    (let [inv-total (/ 1.0 total)]
      (loop [i 0]
        (when (< i n)
          (aset arr i (* (aget arr i) inv-total))
          (recur (inc i)))))
    arr))

(defn pagerank
  "Computes PageRank scores for all nodes in `g` via power iteration with
   dangling-node redistribution (scores sum to `1.0`).

   `opts` (optional map):
   - `:damping`         — damping factor (default `0.85`)
   - `:max-iterations`  — iteration cap (default `100`)
   - `:tolerance`       — L1 convergence threshold (default `1e-6`)
   - `:personalization` — optional map `{node weight}` of non-negative
                          teleportation weights (normalized automatically);
                          when omitted, uniform `1 / V` teleportation is used

   Time complexity: O(k * (V + E))."
  ([g] (pagerank g {}))
  ([g opts]
   (let [n (if (csr/csr? g) (:n g) (model/order g))]
     (if (zero? n)
       {}
       (let [d        (double (get opts :damping 0.85))
             max-iter (long (get opts :max-iterations 100))
             tol      (double (get opts :tolerance 1e-6))
             pers-opt (:personalization opts)
             inv-n    (/ 1.0 (double n))
             {:keys [nodes node->idx in-offsets in-srcs out-degs]} (graph->in-csr g)
             #?(:clj ^doubles pers :cljs pers)
             (when (some? pers-opt)
               (build-personalization-array pers-opt node->idx n))
             #?(:clj ^ints in-off :cljs in-off)   in-offsets
             #?(:clj ^ints in-src :cljs in-src)   in-srcs
             #?(:clj ^ints o-degs :cljs o-degs)   out-degs
             #?(:clj ^doubles inv-od :cljs inv-od) (csr/make-doubles n)
             #?(:clj ^doubles cur0 :cljs cur0)    (csr/make-doubles n)
             #?(:clj ^doubles nxt0 :cljs nxt0)    (csr/make-doubles n)
             #?(:clj ^doubles contrib :cljs contrib) (csr/make-doubles n)
             d-cnt    (loop [i 0 dc 0]
                        (if (< i n)
                          (let [deg (aget o-degs i)]
                            (aset cur0 i (if (some? pers) (aget pers i) inv-n))
                            (if (pos? deg)
                              (do (aset inv-od i (/ 1.0 (double deg)))
                                  (recur (inc i) dc))
                              (do (aset inv-od i 0.0)
                                  (recur (inc i) (inc dc)))))
                          dc))
             #?(:clj ^ints dang :cljs dang) (csr/make-ints d-cnt)]
         (when (pos? d-cnt)
           (loop [i 0 p 0]
             (when (< i n)
               (if (zero? (aget o-degs i))
                 (do (aset dang p (int i)) (recur (inc i) (inc p)))
                 (recur (inc i) p)))))
         (let [final-arr
               (if (some? pers)
                 (loop [iter 0
                        #?(:clj ^doubles cur :cljs cur) cur0
                        #?(:clj ^doubles nxt :cljs nxt) nxt0]
                   (if (>= iter max-iter)
                     cur
                     (let [dang-sum   (loop [k 0 s 0.0]
                                        (if (< k d-cnt)
                                          (recur (inc k) (+ s (aget cur (aget dang k))))
                                          s))
                           tele-scale (+ (- 1.0 d) (* d dang-sum))]
                       (loop [i 0]
                         (when (< i n)
                           (aset contrib i (* (aget cur i) (aget inv-od i)))
                           (recur (inc i))))
                       (let [diff (loop [i 0 acc-diff 0.0]
                                    (if (< i n)
                                      (let [start  (aget in-off i)
                                            end    (aget in-off (inc i))
                                            in-sum (loop [k start s 0.0]
                                                     (if (< k end)
                                                       (recur (inc k) (+ s (aget contrib (aget in-src k))))
                                                       s))
                                            nv     (+ (* tele-scale (aget pers i)) (* d in-sum))]
                                        (aset nxt i nv)
                                        (recur (inc i) (+ acc-diff (abs (- nv (aget cur i))))))
                                      acc-diff))]
                         (if (< diff tol)
                           nxt
                           (recur (inc iter) nxt cur))))))
                 (let [base (* (- 1.0 d) inv-n)]
                   (loop [iter 0
                          #?(:clj ^doubles cur :cljs cur) cur0
                          #?(:clj ^doubles nxt :cljs nxt) nxt0]
                     (if (>= iter max-iter)
                       cur
                       (let [dang-sum (loop [k 0 s 0.0]
                                        (if (< k d-cnt)
                                          (recur (inc k) (+ s (aget cur (aget dang k))))
                                          s))
                             shift    (+ base (* d dang-sum inv-n))]
                         (loop [i 0]
                           (when (< i n)
                             (aset contrib i (* (aget cur i) (aget inv-od i)))
                             (recur (inc i))))
                         (let [diff (loop [i 0 acc-diff 0.0]
                                      (if (< i n)
                                        (let [start  (aget in-off i)
                                              end    (aget in-off (inc i))
                                              in-sum (loop [k start s 0.0]
                                                       (if (< k end)
                                                         (recur (inc k) (+ s (aget contrib (aget in-src k))))
                                                         s))
                                              nv     (+ shift (* d in-sum))]
                                          (aset nxt i nv)
                                          (recur (inc i) (+ acc-diff (abs (- nv (aget cur i))))))
                                        acc-diff))]
                           (if (< diff tol)
                             nxt
                             (recur (inc iter) nxt cur))))))))]
           (doubles->node-map nodes n final-arr)))))))

(defn personalized-pagerank
  "Computes Personalized PageRank biased toward `personalization` — either a
   map `{node weight}` of non-negative teleportation weights or a collection of
   seed node IDs (weighted equally).

   `opts` (optional map): `:damping` (0.85), `:max-iterations` (100),
   `:tolerance` (1e-6).

   Time complexity: O(k * (V + E))."
  ([g personalization] (personalized-pagerank g personalization {}))
  ([g personalization opts]
   (let [pers-map (cond
                    (map? personalization)  personalization
                    (coll? personalization) (zipmap personalization (repeat 1.0))
                    :else (throw (ex-info (str "Expected personalization map or seed collection, got: "
                                               (pr-str personalization))
                                          {:personalization personalization})))]
     (pagerank g (assoc opts :personalization pers-map)))))

;; =============================================================================
;; HITS (Hubs & Authorities)
;; =============================================================================

(defn- l2-normalize
  [m]
  (let [norm (math/sqrt (reduce (fn [s v] (+ s (* v v))) 0.0 (vals m)))]
    (if (pos? norm)
      (reduce-kv (fn [acc k v] (assoc acc k (/ v norm))) {} m)
      m)))

(defn hits
  "Computes Kleinberg's HITS (Hyperlink-Induced Topic Search) hub and authority
   scores via L2-normalized power iteration.

   `opts`: `:max-iterations` (default `100`), `:tolerance` (default `1e-6`).
   Returns `{:hubs {node score}, :authorities {node score}}`."
  ([g] (hits g {}))
  ([g opts]
   (let [n (if (csr/csr? g) (:n g) (model/order g))]
     (if (zero? n)
       {:hubs {} :authorities {}}
       (let [max-iter (long (get opts :max-iterations 100))
             tol      (double (get opts :tolerance 1e-6))
             init-val (/ 1.0 (math/sqrt (double n)))
             {:keys [nodes node->idx in-offsets in-srcs]} (graph->in-csr g)
             {:keys [out-offsets out-dsts]}               (graph->out-csr g nodes node->idx)
             #?(:clj ^ints in-off :cljs in-off)   in-offsets
             #?(:clj ^ints in-src :cljs in-src)   in-srcs
             #?(:clj ^ints out-off :cljs out-off) out-offsets
             #?(:clj ^ints out-dst :cljs out-dst) out-dsts
             #?(:clj ^doubles h0 :cljs h0) (csr/make-doubles n)
             #?(:clj ^doubles h1 :cljs h1) (csr/make-doubles n)
             #?(:clj ^doubles a0 :cljs a0) (csr/make-doubles n)
             #?(:clj ^doubles a1 :cljs a1) (csr/make-doubles n)]
         (loop [i 0]
           (when (< i n)
             (aset h0 i init-val)
             (aset a0 i init-val)
             (recur (inc i))))
         (let [[fh fa]
               (loop [iter 0
                      #?(:clj ^doubles hc :cljs hc) h0
                      #?(:clj ^doubles hn :cljs hn) h1
                      #?(:clj ^doubles ac :cljs ac) a0
                      #?(:clj ^doubles an :cljs an) a1]
                 (if (>= iter max-iter)
                   [hc ac]
                   (do
                     (loop [i 0]
                       (when (< i n)
                         (let [start (aget in-off i)
                               end   (aget in-off (inc i))
                               s     (loop [k start acc 0.0]
                                       (if (< k end)
                                         (recur (inc k) (+ acc (aget hc (aget in-src k))))
                                         acc))]
                           (aset an i (double s)))
                         (recur (inc i))))
                     (l2-normalize-array! an n)
                     (loop [i 0]
                       (when (< i n)
                         (let [start (aget out-off i)
                               end   (aget out-off (inc i))
                               s     (loop [k start acc 0.0]
                                       (if (< k end)
                                         (recur (inc k) (+ acc (aget an (aget out-dst k))))
                                         acc))]
                           (aset hn i (double s)))
                         (recur (inc i))))
                     (l2-normalize-array! hn n)
                     (let [diff (loop [i 0 acc 0.0]
                                  (if (< i n)
                                    (recur (inc i)
                                           (+ acc
                                              (abs (- (aget hn i) (aget hc i)))
                                              (abs (- (aget an i) (aget ac i)))))
                                    acc))]
                       (if (< diff tol)
                         [hn an]
                         (recur (inc iter) hn hc an ac))))))]
           {:hubs        (doubles->node-map nodes n fh)
            :authorities (doubles->node-map nodes n fa)}))))))

;; =============================================================================
;; Eigenvector, Katz & Alpha (Bonacich) Centrality
;; =============================================================================

(defn eigenvector
  "Computes eigenvector centrality via shifted L2-normalized power iteration
   (`(A + I) x`, which shares the exact eigenvectors of `A` while guaranteeing
   convergence on bipartite graphs).
   `opts`: `:max-iterations` (default `100`), `:tolerance` (default `1e-6`)."
  ([g] (eigenvector g {}))
  ([g opts]
   (let [n (if (csr/csr? g) (:n g) (model/order g))]
     (if (zero? n)
       {}
       (let [max-iter (long (get opts :max-iterations 100))
             tol      (double (get opts :tolerance 1e-6))
             init-val (/ 1.0 (math/sqrt (double n)))
             {:keys [nodes in-offsets in-srcs]} (graph->in-csr g)
             #?(:clj ^ints in-off :cljs in-off) in-offsets
             #?(:clj ^ints in-src :cljs in-src) in-srcs
             #?(:clj ^doubles x0 :cljs x0)      (csr/make-doubles n)
             #?(:clj ^doubles x1 :cljs x1)      (csr/make-doubles n)]
         (loop [i 0]
           (when (< i n)
             (aset x0 i init-val)
             (recur (inc i))))
         (let [final-arr
               (loop [iter 0
                      #?(:clj ^doubles cur :cljs cur) x0
                      #?(:clj ^doubles nxt :cljs nxt) x1]
                 (if (>= iter max-iter)
                   cur
                   (do
                     (loop [i 0]
                       (when (< i n)
                         (let [start (aget in-off i)
                               end   (aget in-off (inc i))
                               s     (loop [k start acc (aget cur i)]
                                       (if (< k end)
                                         (recur (inc k) (+ acc (aget cur (aget in-src k))))
                                         acc))]
                           (aset nxt i (double s)))
                         (recur (inc i))))
                     (l2-normalize-array! nxt n)
                     (let [diff (loop [i 0 acc 0.0]
                                  (if (< i n)
                                    (recur (inc i) (+ acc (abs (- (aget nxt i) (aget cur i)))))
                                    acc))]
                       (if (< diff tol)
                         nxt
                         (recur (inc iter) nxt cur))))))]
           (doubles->node-map nodes n final-arr)))))))

(defn alpha
  "Computes Bonacich Alpha centrality: `x_i = alpha * sum_{j -> i} x_j + e_i`.

   `opts` (optional map):
   - `:alpha`          — attenuation factor (default `0.1`)
   - `:exo`            — exogenous weight: scalar number (default `1.0`) or map `{node val}`
   - `:max-iterations` — default `100`
   - `:tolerance`      — L1 convergence threshold (default `1e-6`)"
  ([g] (alpha g {}))
  ([g opts]
   (let [n (if (csr/csr? g) (:n g) (model/order g))]
     (if (zero? n)
       {}
       (let [a        (double (get opts :alpha 0.1))
             exo      (get opts :exo 1.0)
             max-iter (long (get opts :max-iterations 100))
             tol      (double (get opts :tolerance 1e-6))
             {:keys [nodes in-offsets in-srcs]} (graph->in-csr g)
             #?(:clj ^ints in-off :cljs in-off) in-offsets
             #?(:clj ^ints in-src :cljs in-src) in-srcs
             #?(:clj ^doubles exo-arr :cljs exo-arr) (csr/make-doubles n)
             #?(:clj ^doubles x0 :cljs x0)      (csr/make-doubles n)
             #?(:clj ^doubles x1 :cljs x1)      (csr/make-doubles n)]
         (if (map? exo)
           (loop [i 0]
             (when (< i n)
               (let [id (if (some? nodes) (nth nodes i) i)
                     ev (double (get exo id 0.0))]
                 (aset exo-arr i ev)
                 (aset x0 i ev))
               (recur (inc i))))
           (let [ev (double exo)]
             (loop [i 0]
               (when (< i n)
                 (aset exo-arr i ev)
                 (aset x0 i ev)
                 (recur (inc i))))))
         (let [final-arr
               (loop [iter 0
                      #?(:clj ^doubles cur :cljs cur) x0
                      #?(:clj ^doubles nxt :cljs nxt) x1]
                 (if (>= iter max-iter)
                   cur
                   (let [diff (loop [i 0 acc-diff 0.0]
                                (if (< i n)
                                  (let [start  (aget in-off i)
                                        end    (aget in-off (inc i))
                                        in-sum (loop [k start s 0.0]
                                                 (if (< k end)
                                                   (recur (inc k) (+ s (aget cur (aget in-src k))))
                                                   s))
                                        nv     (+ (* a in-sum) (aget exo-arr i))]
                                    (aset nxt i nv)
                                    (recur (inc i) (+ acc-diff (abs (- nv (aget cur i))))))
                                  acc-diff))]
                     (if (< diff tol)
                       nxt
                       (recur (inc iter) nxt cur)))))]
           (doubles->node-map nodes n final-arr)))))))

(defn katz
  "Computes Katz centrality: `x_i = alpha * sum_{j -> i} x_j + beta`, optionally
   L2-normalized (`:normalized?` default `true`).

   `opts`: `:alpha` (default `0.1`), `:beta` (default `1.0`), `:normalized?`
   (default `true`), `:max-iterations` (default `100`), `:tolerance` (default `1e-6`)."
  ([g] (katz g {}))
  ([g opts]
   (let [raw (alpha g (assoc opts :exo (get opts :beta 1.0)))]
     (if (get opts :normalized? true)
       (l2-normalize raw)
       raw))))

(ns jaal.generator.random
  "Random graph generators:
   - Classical models: `erdos-renyi-gnp`, `erdos-renyi-gnm`, `barabasi-albert`,
     `watts-strogatz`, `random-tree`, `random-regular`, `configuration-model`,
     `randomize-degree-sequence`, `power-law-graph`, `geometric`, `geometric-nd`,
     and `waxman`
   - Block & matrix models: `sbm`, `sbm-with-labels`, `dcsbm`, `hsbm`,
     `kronecker`, `kronecker-general`, and `rmat`

   All generators are 100% pure `.cljc` and deterministic when `:seed` is
   provided in `opts`."
  (:require [clojure.math :as math]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- init-nodes
  [n opts]
  (let [kind (get opts :kind :undirected)]
    (reduce (fn [g i] (model/add-node g i)) (model/new-graph kind) (range n))))

;; =============================================================================
;; Erdos-Renyi G(n, p) & G(n, m)
;; =============================================================================

(defn erdos-renyi-gnp
  "Generates an Erdos-Renyi random graph G(n, p) where each possible edge is
   included independently with probability `p` in `[0.0, 1.0]`.
   `opts`: `:kind` (default `:undirected`), `:seed`."
  ([n p] (erdos-renyi-gnp n p {}))
  ([n p opts]
   (if (<= n 0)
     (model/new-graph (get opts :kind :undirected))
     (let [dir?  (= :directed (get opts :kind :undirected))
           pairs (if dir?
                   (for [u (range n) v (range n) :when (not= u v)] [u v])
                   (for [u (range n) v (range (inc u) n)] [u v]))]
       (first
        (reduce (fn [[g st] [u v]]
                  (let [[r st'] (rng/next-double st)]
                    [(if (< r p) (model/add-edge g u v 1) g) st']))
                [(init-nodes n opts) (init-rng opts)]
                pairs))))))

(defn erdos-renyi-gnm
  "Generates an Erdos-Renyi random graph G(n, m) with exactly `m` edges chosen
   uniformly without replacement (clamped to the maximum possible simple edges).
   `opts`: `:kind` (default `:undirected`), `:seed`."
  ([n m] (erdos-renyi-gnm n m {}))
  ([n m opts]
   (if (<= n 0)
     (model/new-graph (get opts :kind :undirected))
     (let [dir?  (= :directed (get opts :kind :undirected))
           pairs (vec (if dir?
                        (for [u (range n) v (range n) :when (not= u v)] [u v])
                        (for [u (range n) v (range (inc u) n)] [u v])))
           k     (min (max 0 m) (count pairs))
           [shuffled _] (rng/shuffle (init-rng opts) pairs)]
       (reduce (fn [g [u v]] (model/add-edge g u v 1))
               (init-nodes n opts)
               (subvec shuffled 0 k))))))

;; =============================================================================
;; Barabasi-Albert (Preferential Attachment)
;; =============================================================================

(defn barabasi-albert
  "Generates a Barabasi-Albert scale-free graph on `n` vertices where each new
   vertex attaches to `m` existing vertices with probability proportional to
   degree (`1 <= m < n`). `opts`: `:kind` (default `:undirected`), `:seed`."
  ([n m] (barabasi-albert n m {}))
  ([n m opts]
   (let [kind (get opts :kind :undirected)]
     (cond
       (or (<= n 0) (<= m 0))
       (init-nodes (max 0 n) opts)

       (>= m n)
       ;; Complete graph fallback when m >= n
       (let [pairs (if (= :directed kind)
                     (for [u (range n) v (range n) :when (not= u v)] [u v])
                     (for [u (range n) v (range (inc u) n)] [u v]))]
         (reduce (fn [g [u v]] (model/add-edge g u v 1)) (init-nodes n opts) pairs))

       :else
       ;; Start with a clique on 0..m (m+1 nodes, each degree m)
       (let [m0    (inc m)
             g0    (reduce (fn [g [u v]] (model/add-edge g u v 1))
                           (init-nodes n opts)
                           (for [u (range m0) v (range (inc u) m0)] [u v]))
             ;; Repeated-endpoint bag for O(1) preferential sampling
             bag0  (vec (for [u (range m0) _ (range m)] u))]
         (loop [u   m0
                g   g0
                bag bag0
                st  (init-rng opts)]
           (if (>= u n)
             g
             (let [[targets st']
                   (loop [ts #{}
                          s  st]
                     (if (= (count ts) m)
                       [ts s]
                       (let [[pick s'] (rng/rand-nth s bag)]
                         (recur (conj ts pick) s'))))
                   g'   (reduce (fn [acc t] (model/add-edge acc u t 1)) g targets)
                   bag' (reduce (fn [b t] (-> b (conj u) (conj t))) bag targets)]
               (recur (inc u) g' bag' st')))))))))

;; =============================================================================
;; Watts-Strogatz (Small-World)
;; =============================================================================

(defn watts-strogatz
  "Generates a Watts-Strogatz small-world graph on `n` vertices: starts with a
   ring lattice where each vertex connects to `k` nearest neighbors (`k` even,
   `< n`), then rewires each right-hand edge with probability `p`.
   `opts`: `:kind` (default `:undirected`), `:seed`."
  ([n k p] (watts-strogatz n k p {}))
  ([n k p opts]
   (if (<= n 0)
     (model/new-graph (get opts :kind :undirected))
     (let [half-k (min (quot (max 0 k) 2) (quot (dec n) 2))
           g0     (reduce (fn [g [u v]] (model/add-edge g u v 1))
                          (init-nodes n opts)
                          (for [u (range n)
                                d (range 1 (inc half-k))]
                            [u (mod (+ u d) n)]))]
       (first
        (reduce (fn [[g st] [u d]]
                  (let [v       (mod (+ u d) n)
                        [r st1] (rng/next-double st)]
                    (if (and (< r p) (> n (inc (model/out-degree g u))))
                      (let [cand (loop [s st1]
                                   (let [[w s'] (rng/next-int s n)]
                                     (if (and (not= w u) (not (model/has-edge? g u w)))
                                       [w s']
                                       (recur s'))))
                            [w st2] cand]
                        [(-> g (model/remove-edge u v) (model/add-edge u w 1)) st2])
                      [g st1])))
                [g0 (init-rng opts)]
                (for [d (range 1 (inc half-k))
                      u (range n)]
                  [u d])))))))

;; =============================================================================
;; Random Tree (Uniform Labeled Tree via Prufer Sequence)
;; =============================================================================

(defn random-tree
  "Generates a uniformly random labeled tree on `n` vertices using a random
   Prufer sequence. `opts`: `:kind` (default `:undirected`), `:seed`."
  ([n] (random-tree n {}))
  ([n opts]
   (cond
     (<= n 0) (model/new-graph (get opts :kind :undirected))
     (= n 1)  (init-nodes 1 opts)
     (= n 2)  (model/add-edge (init-nodes 2 opts) 0 1 1)
     :else
     (let [[prufer _]
           (loop [i 0 acc [] st (init-rng opts)]
             (if (>= i (- n 2))
               [acc st]
               (let [[v st'] (rng/next-int st n)]
                 (recur (inc i) (conj acc v) st'))))
           deg0 (reduce (fn [d v] (update d v inc))
                        (vec (repeat n 1))
                        prufer)
           [g1 deg1]
           (reduce (fn [[g deg] p]
                     (let [leaf (loop [i 0]
                                  (if (= 1 (nth deg i)) i (recur (inc i))))]
                       [(model/add-edge g leaf p 1)
                        (-> deg (update leaf dec) (update p dec))]))
                   [(init-nodes n opts) deg0]
                   prufer)
           last-two (keep-indexed (fn [i d] (when (= 1 d) i)) deg1)]
       (model/add-edge g1 (first last-two) (second last-two) 1)))))

;; =============================================================================
;; Random Regular & Configuration Model
;; =============================================================================

(defn- try-pair-stubs
  [stubs st]
  (let [[shuf st'] (rng/shuffle st stubs)
        m          (quot (count shuf) 2)]
    (loop [i    0
           seen #{}
           acc  []]
      (if (>= i m)
        [acc st']
        (let [u (nth shuf (* 2 i))
              v (nth shuf (inc (* 2 i)))
              k (hash-set u v)]
          (if (or (= u v) (contains? seen k))
            [nil st']
            (recur (inc i) (conj seen k) (conj acc [u v]))))))))

(defn random-regular
  "Generates a random `d`-regular simple graph on `n` vertices (`0 <= d < n`,
   `n * d` even). Returns `nil` if no simple `d`-regular graph exists for `(n, d)`.
   `opts`: `:kind` (default `:undirected`), `:seed`, `:max-attempts` (default `500`)."
  ([n d] (random-regular n d {}))
  ([n d opts]
   (cond
     (or (neg? n) (neg? d) (and (pos? n) (>= d n)) (odd? (* n d)))
     nil

     (or (zero? n) (zero? d))
     (init-nodes n opts)

     :else
     (let [stubs        (vec (for [u (range n) _ (range d)] u))
           max-attempts (get opts :max-attempts 500)]
       (loop [attempt 0
              st      (init-rng opts)]
         (when (< attempt max-attempts)
           (let [[edges st'] (try-pair-stubs stubs st)]
             (if (some? edges)
               (reduce (fn [g [u v]] (model/add-edge g u v 1)) (init-nodes n opts) edges)
               (recur (inc attempt) st')))))))))

(defn configuration-model
  "Generates a simple undirected graph from a desired `degree-sequence`
   (sum must be even) by randomly pairing half-edges and dropping self-loops
   and parallel edges. `opts`: `:seed`."
  ([degree-sequence] (configuration-model degree-sequence {}))
  ([degree-sequence opts]
   (let [degs (vec degree-sequence)
         n    (count degs)]
     (when (odd? (reduce + 0 degs))
       (throw (ex-info "Sum of degree-sequence must be even" {:sum (reduce + 0 degs)})))
     (let [stubs      (vec (for [[u d] (map-indexed vector degs)
                                 _     (range (max 0 d))]
                             u))
           [shuf _]   (rng/shuffle (init-rng opts) stubs)
           m          (quot (count shuf) 2)]
       (loop [i 0 g (init-nodes n {:kind :undirected})]
         (if (>= i m)
           g
           (let [u (nth shuf (* 2 i))
                 v (nth shuf (inc (* 2 i)))]
             (recur (inc i)
                    (if (or (= u v) (model/has-edge? g u v))
                      g
                      (model/add-edge g u v 1))))))))))

(defn randomize-degree-sequence
  "Randomizes simple undirected graph `g` via double-edge swaps (Maslov-Sneppen)
   while preserving the exact degree of every vertex.
   `opts`: `:swaps` (default `(* 5 (max 1 (model/edge-count g)))`), `:seed`."
  ([g] (randomize-degree-sequence g {}))
  ([g opts]
   (when-not (model/undirected? g)
     (throw (ex-info "randomize-degree-sequence expects an undirected graph"
                     {:kind (:kind g)})))
   (let [edges0 (vec (for [[u nbrs] (:out-edges g)
                           v        (keys nbrs)
                           :when    (neg? (compare u v))]
                       [u v]))
         m      (count edges0)
         swaps  (get opts :swaps (* 5 (max 1 m)))]
     (if (< m 2)
       g
       (loop [i     0
              cur-g g
              es    edges0
              st    (init-rng opts)]
         (if (>= i swaps)
           cur-g
           (let [[i1 st1] (rng/next-int st m)
                 [i2 st2] (rng/next-int st1 m)]
             (if (= i1 i2)
               (recur (inc i) cur-g es st2)
               (let [[a b] (nth es i1)
                     [c d] (nth es i2)
                     [flip st3] (rng/next-int st2 2)
                     [c d] (if (zero? flip) [c d] [d c])]
                 (if (and (distinct? a b c d)
                          (not (model/has-edge? cur-g a d))
                          (not (model/has-edge? cur-g c b)))
                   (let [g' (-> cur-g
                                (model/remove-edge a b)
                                (model/remove-edge c d)
                                (model/add-edge a d 1)
                                (model/add-edge c b 1))
                         es' (-> es (assoc i1 [a d]) (assoc i2 [c b]))]
                     (recur (inc i) g' es' st3))
                   (recur (inc i) cur-g es st3)))))))))))

(defn power-law-graph
  "Generates a graph with an approximate power-law degree sequence (`P(k) ~ k^-gamma`)
   via inverse-CDF sampling + configuration model.
   `opts`: `:gamma` (default `2.5`), `:min-degree` (default `1`), `:seed`."
  ([n] (power-law-graph n {}))
  ([n opts]
   (if (<= n 1)
     (init-nodes (max 0 n) {:kind :undirected})
     (let [gamma   (double (get opts :gamma 2.5))
           min-deg (max 1 (min (dec n) (get opts :min-degree 1)))
           max-deg (dec n)
           ;; Precompute discrete power-law CDF over min-deg..max-deg
           ks      (vec (range min-deg (inc max-deg)))
           weights (mapv #(math/pow (double %) (- gamma)) ks)
           total-w (reduce + 0.0 weights)
           cdf     (vec (reductions + (map #(/ % total-w) weights)))
           [degs st']
           (loop [i 0 acc [] st (init-rng opts)]
             (if (>= i n)
               [acc st]
               (let [[r st1] (rng/next-double st)
                     k       (loop [j 0]
                               (if (or (>= j (dec (count ks))) (<= r (nth cdf j)))
                                 (nth ks j)
                                 (recur (inc j))))]
                 (recur (inc i) (conj acc k) st1))))
           degs' (if (odd? (reduce + 0 degs))
                   (update degs 0 #(if (< % max-deg) (inc %) (max 0 (dec %))))
                   degs)]
       (configuration-model degs' {:seed (first (rng/next-u32 st'))})))))

;; =============================================================================
;; Spatial Models: Geometric (2D & N-D) & Waxman
;; =============================================================================

(defn- euclid-dist
  [p1 p2]
  (math/sqrt (reduce + 0.0 (map (fn [a b] (let [d (- a b)] (* d d))) p1 p2))))

(defn geometric-nd
  "Generates an `n`-node random geometric graph in the `dim`-dimensional unit
   hypercube `[0, 1)^dim`, connecting pairs within Euclidean distance `radius`.
   Node data stores the coordinate vector `[x_0 ... x_{dim-1}]`.
   `opts`: `:seed`."
  ([n radius dim] (geometric-nd n radius dim {}))
  ([n radius dim opts]
   (if (<= n 0)
     (model/undirected)
     (let [d (max 1 dim)
           [coords _]
           (loop [i 0 pts [] st (init-rng opts)]
             (if (>= i n)
               [pts st]
               (let [[pt st'] (loop [j 0 v [] s st]
                                (if (>= j d)
                                  [v s]
                                  (let [[x s'] (rng/next-double s)]
                                    (recur (inc j) (conj v x) s'))))]
                 (recur (inc i) (conj pts pt) st'))))
           g0 (reduce-kv (fn [g i pt] (model/add-node g i pt)) (model/undirected) coords)]
       (reduce (fn [g [u v]]
                 (if (<= (euclid-dist (nth coords u) (nth coords v)) radius)
                   (model/add-edge g u v 1)
                   g))
               g0
               (for [u (range n) v (range (inc u) n)] [u v]))))))

(defn geometric
  "Generates an `n`-node 2D random geometric graph in `[0, 1)^2` with connection
   threshold `radius`. Node data stores `[x y]`. `opts`: `:seed`."
  ([n radius] (geometric n radius {}))
  ([n radius opts] (geometric-nd n radius 2 opts)))

(defn waxman
  "Generates an `n`-node Waxman spatial network in `[0, 1)^2` where edge `(u, v)`
   exists with probability `alpha * exp(-dist(u, v) / (beta * L))` (`L = sqrt(2)`).
   `opts`: `:alpha` (default `0.4`), `:beta` (default `0.2`), `:seed`."
  ([n] (waxman n {}))
  ([n opts]
   (if (<= n 0)
     (model/undirected)
     (let [alpha (double (get opts :alpha 0.4))
           beta  (double (get opts :beta 0.2))
           l-max (math/sqrt 2.0)
           [coords st1]
           (loop [i 0 pts [] st (init-rng opts)]
             (if (>= i n)
               [pts st]
               (let [[x s1] (rng/next-double st)
                     [y s2] (rng/next-double s1)]
                 (recur (inc i) (conj pts [x y]) s2))))
           g0 (reduce-kv (fn [g i pt] (model/add-node g i pt)) (model/undirected) coords)]
       (first
        (reduce (fn [[g st] [u v]]
                  (let [d       (euclid-dist (nth coords u) (nth coords v))
                        p       (* alpha (math/exp (/ (- d) (* beta l-max))))
                        [r st'] (rng/next-double st)]
                    [(if (< r p) (model/add-edge g u v 1) g) st']))
                [g0 st1]
                (for [u (range n) v (range (inc u) n)] [u v])))))))

;; =============================================================================
;; Block & Matrix Models: SBM, DCSBM, HSBM, Kronecker, R-MAT
;; =============================================================================

(defn sbm-with-labels
  "Generates a Stochastic Block Model (SBM) graph on `n` vertices partitioned
   into `k` balanced communities (`0..k-1`), with intra-community probability
   `p-in` and inter-community probability `p-out`.

   Returns `{:graph <Graph> :communities {node comm-id ...}}` (node data is also
   set to its community ID).
   `opts`: `:kind` (default `:undirected`), `:seed`."
  ([n k p-in p-out] (sbm-with-labels n k p-in p-out {}))
  ([n k p-in p-out opts]
   (let [kind (get opts :kind :undirected)]
     (if (or (<= n 0) (<= k 0))
       {:graph (model/new-graph kind) :communities {}}
       (let [k'    (min n k)
             comms (into {} (for [u (range n)] [u (mod u k')]))
             g0    (reduce-kv model/add-node (model/new-graph kind) comms)
             dir?  (= :directed kind)
             pairs (if dir?
                     (for [u (range n) v (range n) :when (not= u v)] [u v])
                     (for [u (range n) v (range (inc u) n)] [u v]))
             g1    (first
                    (reduce (fn [[g st] [u v]]
                              (let [p       (if (= (get comms u) (get comms v)) p-in p-out)
                                    [r st'] (rng/next-double st)]
                                [(if (< r p) (model/add-edge g u v 1) g) st']))
                            [g0 (init-rng opts)]
                            pairs))]
         {:graph g1 :communities comms})))))

(defn sbm
  "Generates a Stochastic Block Model graph on `n` vertices with `k` communities.
   Returns the `Graph` (with community ID as node data)."
  ([n k p-in p-out] (sbm n k p-in p-out {}))
  ([n k p-in p-out opts] (:graph (sbm-with-labels n k p-in p-out opts))))

(defn dcsbm
  "Generates a Degree-Corrected Stochastic Block Model (DCSBM) on `n` vertices
   with `k` communities, scaling edge probabilities by per-node degree weights
   `:theta` (defaults to Zipfian weights `1 / (rank + 1)^0.5` normalized to mean 1).
   Returns `{:graph <Graph> :communities {node comm-id}}`.
   `opts`: `:kind`, `:theta`, `:seed`."
  ([n k p-in p-out] (dcsbm n k p-in p-out {}))
  ([n k p-in p-out opts]
   (let [kind (get opts :kind :undirected)]
     (if (or (<= n 0) (<= k 0))
       {:graph (model/new-graph kind) :communities {}}
       (let [k'        (min n k)
             comms     (into {} (for [u (range n)] [u (mod u k')]))
             raw-theta (or (:theta opts)
                           (mapv #(/ 1.0 (math/sqrt (double (inc (quot % k'))))) (range n)))
             mean-t    (/ (reduce + 0.0 raw-theta) (double n))
             theta     (mapv #(/ (double %) (max 1e-9 mean-t)) raw-theta)
             g0        (reduce-kv model/add-node (model/new-graph kind) comms)
             dir?      (= :directed kind)
             pairs     (if dir?
                         (for [u (range n) v (range n) :when (not= u v)] [u v])
                         (for [u (range n) v (range (inc u) n)] [u v]))
             g1        (first
                        (reduce (fn [[g st] [u v]]
                                  (let [base-p  (if (= (get comms u) (get comms v)) p-in p-out)
                                        p       (min 1.0 (* base-p (nth theta u) (nth theta v)))
                                        [r st'] (rng/next-double st)]
                                    [(if (< r p) (model/add-edge g u v 1) g) st']))
                                [g0 (init-rng opts)]
                                pairs))]
         {:graph g1 :communities comms})))))

(defn hsbm
  "Generates a Hierarchical Stochastic Block Model (HSBM) on `n` vertices with
   `branching` sub-blocks per level and `level-probs` `[p-leaf ... p-root]`
   (ordered from finest intra-community probability to coarsest top-level
   inter-community probability).
   Returns `{:graph <Graph> :communities {node leaf-comm-id}}`.
   `opts`: `:kind`, `:seed`."
  ([n branching level-probs] (hsbm n branching level-probs {}))
  ([n branching level-probs opts]
   (let [kind   (get opts :kind :undirected)
         probs  (vec level-probs)
         levels (count probs)
         b      (max 2 branching)]
     (if (or (<= n 0) (zero? levels))
       {:graph (model/new-graph kind) :communities {}}
       (let [num-leaves (long (math/pow (double b) (double (dec levels))))
             comms      (into {} (for [u (range n)] [u (mod u num-leaves)]))
             ;; LCA depth between two leaf community IDs
             lca-level  (fn [c1 c2]
                          (loop [a c1 x c2 lvl 0]
                            (if (or (= a x) (>= lvl (dec levels)))
                              lvl
                              (recur (quot a b) (quot x b) (inc lvl)))))
             g0         (reduce-kv model/add-node (model/new-graph kind) comms)
             dir?       (= :directed kind)
             pairs      (if dir?
                          (for [u (range n) v (range n) :when (not= u v)] [u v])
                          (for [u (range n) v (range (inc u) n)] [u v]))
             g1         (first
                         (reduce (fn [[g st] [u v]]
                                   (let [lvl     (lca-level (get comms u) (get comms v))
                                         p       (nth probs lvl)
                                         [r st'] (rng/next-double st)]
                                     [(if (< r p) (model/add-edge g u v 1) g) st']))
                                 [g0 (init-rng opts)]
                                 pairs))]
         {:graph g1 :communities comms})))))

(defn kronecker-general
  "Generates a stochastic Kronecker graph from an `m x m` probability initiator
   matrix `initiator` raised to power `k` (`m^k` vertices).
   `opts`: `:kind` (default `:undirected`), `:seed`."
  ([k initiator] (kronecker-general k initiator {}))
  ([k initiator opts]
   (let [mat  (mapv vec initiator)
         m    (count mat)
         kind (get opts :kind :undirected)]
     (if (or (<= k 0) (zero? m))
       (init-nodes (if (zero? k) 1 0) opts)
       (let [n     (long (math/pow (double m) (double k)))
             dir?  (= :directed kind)
             pairs (if dir?
                     (for [u (range n) v (range n) :when (not= u v)] [u v])
                     (for [u (range n) v (range (inc u) n)] [u v]))
             prob  (fn [u v]
                     (loop [i 0 a u b v p 1.0]
                       (if (>= i k)
                         p
                         (recur (inc i)
                                (quot a m)
                                (quot b m)
                                (* p (double (get-in mat [(rem a m) (rem b m)])))))))]
         (first
          (reduce (fn [[g st] [u v]]
                    (let [[r st'] (rng/next-double st)]
                      [(if (< r (prob u v)) (model/add-edge g u v 1) g) st']))
                  [(init-nodes n opts) (init-rng opts)]
                  pairs)))))))

(defn kronecker
  "Generates a 2x2 stochastic Kronecker graph on `2^k` vertices using
   `initiator` (default `[[0.9 0.5] [0.5 0.1]]`).
   `opts`: `:kind` (default `:undirected`), `:seed`."
  ([k] (kronecker k [[0.9 0.5] [0.5 0.1]] {}))
  ([k initiator] (kronecker k initiator {}))
  ([k initiator opts] (kronecker-general k initiator opts)))

(defn rmat
  "Generates an R-MAT (Recursive Matrix) scale-free graph on `2^k` vertices by
   sampling `num-edges` quadrant descents.

   `opts` (optional map):
   - `:a` (0.57), `:b` (0.19), `:c` (0.19), `:d` (0.05) — quadrant probabilities
   - `:kind` — `:directed` (default) or `:undirected`
   - `:seed` — optional integer seed"
  ([k num-edges] (rmat k num-edges {}))
  ([k num-edges opts]
   (let [kind (get opts :kind :directed)
         a    (double (get opts :a 0.57))
         b    (double (get opts :b 0.19))
         c    (double (get opts :c 0.19))
         ab   (+ a b)
         abc  (+ ab c)]
     (if (<= k 0)
       (init-nodes (if (zero? k) 1 0) {:kind kind})
       (let [n (bit-shift-left 1 k)]
         (loop [e  0
                g  (init-nodes n {:kind kind})
                st (init-rng opts)]
           (if (>= e num-edges)
             g
             (let [[u v st']
                   (loop [lvl 0 r0 0 c0 0 span n s st]
                     (if (>= lvl k)
                       [r0 c0 s]
                       (let [[x s'] (rng/next-double s)
                             half   (bit-shift-right span 1)]
                         (cond
                           (< x a)   (recur (inc lvl) r0 c0 half s')
                           (< x ab)  (recur (inc lvl) r0 (+ c0 half) half s')
                           (< x abc) (recur (inc lvl) (+ r0 half) c0 half s')
                           :else     (recur (inc lvl) (+ r0 half) (+ c0 half) half s')))))]
               (recur (inc e)
                      (if (or (= u v) (model/has-edge? g u v))
                        g
                        (model/add-edge g u v 1))
                      st')))))))))

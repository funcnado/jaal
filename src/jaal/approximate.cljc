(ns jaal.approximate
  "Randomized and heuristic approximation algorithms for large graphs:
   - `diameter` (multi-sweep double-BFS/Dijkstra lower bound)
   - `betweenness` (sampled Brandes)
   - `closeness` & `harmonic` (Eppstein-Wang pivot sampling)
   - `average-path-length` & `global-efficiency` (pivot sampling)
   - `transitivity` (wedge sampling)
   - `vertex-cover` (Gavril 2-approximation via maximal matching)
   - `max-clique` (greedy high-degree clique heuristic)
   - `tree-decomposition` & `treewidth-upper-bound` (elimination heuristics)

   All randomized routines support deterministic `:seed` via `jaal.internal.rng`."
  (:require [clojure.math :as math]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]
            [jaal.pathfinding.brandes :as brandes]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]
            [jaal.property.impl.tree-decomposition :as td]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- sample-nodes
  [nodes k opts]
  (let [v          (vec nodes)
        n          (count v)
        k'         (min n (max 1 k))
        [shuf _]   (rng/shuffle (init-rng opts) v)]
    (subvec shuf 0 k')))

;; =============================================================================
;; Multi-Sweep Diameter Lower Bound
;; =============================================================================

(defn- farthest-node
  [dists cmp]
  (reduce-kv (fn [[bu bd :as best] u d]
               (if (or (nil? bu) (pos? (cmp d bd))) [u d] best))
             [nil nil]
             dists))

(defn diameter
  "Estimates the diameter of `g` using multi-sweep double-search (2-sweep from
   each random start node), returning a tight lower bound on the exact diameter.
   Returns `nil` if `g` is empty or disconnected.

   `opts`: `:sweeps` (default `4`), `:seed`, `:zero`, `:add`, `:compare`."
  ([g] (diameter g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (cond
       (zero? n) nil
       (= n 1)   (get opts :zero 0)
       :else
       (let [cmp    (get opts :compare compare)
             sweeps (get opts :sweeps 4)
             starts (sample-nodes nodes sweeps opts)]
         (reduce (fn [best start]
                   (let [d1 (dijkstra/single-source-distances g start opts)]
                     (if (< (count d1) n)
                       (reduced nil)
                       (let [[far1 dist1] (farthest-node d1 cmp)
                             d2           (dijkstra/single-source-distances g far1 opts)]
                         (if (< (count d2) n)
                           (reduced nil)
                           (let [[_ dist2] (farthest-node d2 cmp)
                                 cand      (if (pos? (cmp dist2 dist1)) dist2 dist1)]
                             (if (or (nil? best) (pos? (cmp cand best)))
                               cand
                               best)))))))
                 nil
                 starts))))))

;; =============================================================================
;; Sampled Betweenness, Closeness, Harmonic, APL & Global Efficiency
;; =============================================================================

(defn betweenness
  "Approximates node betweenness centrality by sampling `:samples` source nodes
   (default `max(1, floor(sqrt(V)))`) and scaling Brandes dependencies by `V / k`.
   `opts`: `:samples`, `:seed`, `:zero`, `:add`, `:compare`."
  ([g] (betweenness g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (zero? n)
       {}
       (let [k       (get opts :samples (max 1 (long (math/sqrt (double n)))))
             sampled (sample-nodes nodes k opts)
             k-act   (count sampled)
             undir?  (model/undirected? g)
             raw     (reduce (fn [acc s]
                               (let [disc (brandes/discovery g s opts)
                                     deps (dissoc (brandes/accumulate-node-dependencies disc) s)]
                                 (reduce-kv (fn [m v d] (update m v + d)) acc deps)))
                             (zipmap nodes (repeat 0.0))
                             sampled)
             scale   (* (/ (double n) (double k-act))
                        (if undir? 0.5 1.0))]
         (reduce-kv (fn [m u v] (assoc m u (* v scale))) {} raw))))))

(defn closeness
  "Approximates closeness centrality for all nodes via Eppstein-Wang pivot
   sampling on the transposed graph (`O(k * (E + V log V))`).
   `opts`: `:samples` (default `sqrt(V)`), `:seed`, `:zero`, `:add`, `:compare`, `:to-float`."
  ([g] (closeness g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (<= n 1)
       (zipmap nodes (repeat 0.0))
       (let [to-float (get opts :to-float double)
             k        (get opts :samples (max 1 (long (math/sqrt (double n)))))
             pivots   (sample-nodes nodes k opts)
             k-act    (count pivots)
             gt       (model/transpose g)
             p-dists  (mapv #(dijkstra/single-source-distances gt % opts) pivots)]
         (reduce (fn [acc u]
                   (let [sum-d (reduce (fn [s dm]
                                         (if (contains? dm u)
                                           (+ s (to-float (get dm u)))
                                           (reduced ::disc)))
                                       0.0
                                       p-dists)
                         score (if (or (= ::disc sum-d) (<= sum-d 0.0))
                                 0.0
                                 (/ (* (double k-act) (double (dec n)))
                                    (* (double n) sum-d)))]
                     (assoc acc u score)))
                 {}
                 nodes))))))

(defn harmonic
  "Approximates harmonic centrality for all nodes via pivot sampling on the
   transposed graph.
   `opts`: `:samples` (default `sqrt(V)`), `:seed`, `:zero`, `:add`, `:compare`, `:to-float`."
  ([g] (harmonic g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (<= n 1)
       (zipmap nodes (repeat 0.0))
       (let [to-float (get opts :to-float double)
             k        (get opts :samples (max 1 (long (math/sqrt (double n)))))
             pivots   (sample-nodes nodes k opts)
             k-act    (count pivots)
             gt       (model/transpose g)
             p-dists  (mapv #(dijkstra/single-source-distances gt % opts) pivots)
             scale    (/ (double n) (* (double k-act) (double (dec n))))]
         (reduce (fn [acc u]
                   (let [sum-r (reduce (fn [s dm]
                                         (if (contains? dm u)
                                           (let [df (to-float (get dm u))]
                                             (if (pos? df) (+ s (/ 1.0 df)) s))
                                           s))
                                       0.0
                                       p-dists)]
                     (assoc acc u (* sum-r scale))))
                 {}
                 nodes))))))

(defn average-path-length
  "Approximates average shortest-path length by averaging single-source distances
   from `:samples` random pivots. Returns `nil` if `n <= 1` or disconnected.
   `opts`: `:samples` (default `sqrt(V)`), `:seed`, `:zero`, `:add`, `:compare`, `:to-float`."
  ([g] (average-path-length g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (when (>= n 2)
       (let [to-float (get opts :to-float double)
             k        (get opts :samples (max 1 (long (math/sqrt (double n)))))
             pivots   (sample-nodes nodes k opts)
             k-act    (count pivots)
             total    (reduce (fn [acc u]
                                (let [dists (dijkstra/single-source-distances g u opts)]
                                  (if (< (count dists) n)
                                    (reduced nil)
                                    (reduce-kv (fn [s v d]
                                                 (if (= v u) s (+ s (to-float d))))
                                               acc
                                               dists))))
                              0.0
                              pivots)]
         (when (some? total)
           (/ total (double (* k-act (dec n))))))))))

(defn global-efficiency
  "Approximates global efficiency by sampling `:samples` source pivots.
   Returns `0.0` for `n <= 1`.
   `opts`: `:samples` (default `sqrt(V)`), `:seed`, `:zero`, `:add`, `:compare`, `:to-float`."
  ([g] (global-efficiency g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (<= n 1)
       0.0
       (let [to-float (get opts :to-float double)
             k        (get opts :samples (max 1 (long (math/sqrt (double n)))))
             pivots   (sample-nodes nodes k opts)
             k-act    (count pivots)
             total    (reduce (fn [acc u]
                                (let [dists (dijkstra/single-source-distances g u opts)]
                                  (reduce-kv (fn [s v d]
                                               (if (= v u)
                                                 s
                                                 (let [df (to-float d)]
                                                   (if (pos? df) (+ s (/ 1.0 df)) s))))
                                             acc
                                             dists)))
                              0.0
                              pivots)]
         (/ total (double (* k-act (dec n)))))))))

;; =============================================================================
;; Wedge-Sampling Transitivity (Global Clustering Coefficient)
;; =============================================================================

(defn transitivity
  "Approximates global transitivity (`3 * triangles / wedges`) of undirected
   graph `g` via uniform wedge sampling (Schank & Wagner).

   `opts`: `:samples` (default `1000`), `:seed`."
  ([g] (transitivity g {}))
  ([g opts]
   (when-not (model/undirected? g)
     (throw (ex-info "transitivity expects an undirected graph" {:kind (:kind g)})))
   (let [adj    (reduce-kv (fn [m u _]
                             (assoc m u (vec (disj (set (keys (get-in g [:out-edges u]))) u))))
                           {}
                           (:nodes g))
         wedges (vec (keep (fn [[u nbrs]]
                             (let [d (count nbrs)]
                               (when (>= d 2)
                                 [u (quot (* d (dec d)) 2)])))
                           adj))
         total  (reduce (fn [s [_ w]] (+ s w)) 0 wedges)]
     (if (zero? total)
       0.0
       (let [samples (max 1 (get opts :samples 1000))
             ;; Cumulative wedge weights for O(log V) binary-search center sampling
             cdf     (vec (reductions + (map second wedges)))
             pick-center
             (fn [target]
               (loop [lo 0 hi (dec (count cdf))]
                 (if (= lo hi)
                   (first (nth wedges lo))
                   (let [mid (quot (+ lo hi) 2)]
                     (if (< target (nth cdf mid))
                       (recur lo mid)
                       (recur (inc mid) hi))))))]
         (loop [i      0
                closed 0
                st     (init-rng opts)]
           (if (>= i samples)
             (/ (double closed) (double samples))
             (let [[t st1]  (rng/next-int st total)
                   u        (pick-center t)
                   nbrs     (get adj u)
                   d        (count nbrs)
                   [i1 st2] (rng/next-int st1 d)
                   [i2 st3] (rng/next-int st2 (dec d))
                   i2'      (if (>= i2 i1) (inc i2) i2)
                   v1       (nth nbrs i1)
                   v2       (nth nbrs i2')]
               (recur (inc i)
                      (if (model/has-edge? g v1 v2) (inc closed) closed)
                      st3)))))))))

;; =============================================================================
;; NP-Hard Graph Approximations: Vertex Cover (2-Approx) & Greedy Max Clique
;; =============================================================================

(defn vertex-cover
  "Computes a guaranteed 2-approximation of the Minimum Vertex Cover for
   undirected graph `g` using Gavril's maximal-matching algorithm (includes both
   endpoints of every edge in a maximal matching; `|cover| <= 2 * OPT`).

   Returns a set of vertex IDs `#{...}`. Throws if `g` is directed.
   Time complexity: O(V + E)."
  [g]
  (when-not (model/undirected? g)
    (throw (ex-info "vertex-cover expects an undirected graph" {:kind (:kind g)})))
  (reduce-kv (fn [cover u nbrs]
               (if (contains? cover u)
                 cover
                 (if-let [v (some (fn [nb]
                                    (when (and (not= nb u) (not (contains? cover nb)))
                                      nb))
                                  (keys nbrs))]
                   (conj cover u v)
                   ;; Self-loop on u requires u in cover
                   (if (contains? nbrs u)
                     (conj cover u)
                     cover))))
             #{}
             (:out-edges g)))

(defn max-clique
  "Finds a large clique in undirected graph `g` using a fast greedy high-degree
   heuristic (repeatedly selects the candidate with highest degree inside the
   remaining candidate set).

   Returns a valid clique set `#{...}`. Throws if `g` is directed.
   Time complexity: O(V^2)."
  [g]
  (when-not (model/undirected? g)
    (throw (ex-info "max-clique expects an undirected graph" {:kind (:kind g)})))
  (let [adj (reduce-kv (fn [m u _]
                         (assoc m u (disj (set (keys (get-in g [:out-edges u]))) u)))
                       {}
                       (:nodes g))]
    (loop [candidates (set (keys adj))
           clique     #{}]
      (if (empty? candidates)
        clique
        (let [best (first
                    (reduce (fn [[bu bd :as b] u]
                              (let [d (count (filter candidates (get adj u)))]
                                (if (or (nil? bu) (> d bd)) [u d] b)))
                            [nil -1]
                            candidates))
              next-cands (reduce (fn [s u]
                                   (if (contains? (get adj best) u) (conj s u) s))
                                 #{}
                                 candidates)]
          (recur next-cands (conj clique best)))))))

;; =============================================================================
;; Tree Decomposition & Treewidth Upper Bound (Delegation)
;; =============================================================================

(def ^{:arglists '([g] [g opts])} tree-decomposition
  "Constructs a heuristic tree decomposition (delegates to `jaal.property.impl.tree-decomposition`)."
  td/tree-decomposition)

(def ^{:arglists '([g] [g opts])} treewidth-upper-bound
  "Returns a heuristic treewidth upper bound (delegates to `jaal.property.impl.tree-decomposition`)."
  td/treewidth-upper-bound)

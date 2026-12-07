(ns jaal.health
  "Graph health, distance, assortativity, and efficiency metrics:
   `eccentricity`, `diameter`, `radius`, `assortativity`,
   `average-path-length`, `efficiency`, `global-efficiency`,
   `local-efficiency`, and `average-local-efficiency`."
  (:require [jaal.model :as model]
            [jaal.pathfinding.dijkstra :as dijkstra]
            [jaal.transform :as tx]))

(defn- safe-inv
  [d to-float]
  (let [df (to-float d)]
    (if (pos? df) (/ 1.0 df) 0.0)))

;; =============================================================================
;; Eccentricity, Diameter & Radius
;; =============================================================================

(defn eccentricity
  "Computes the eccentricity of `node` in `g` — the maximum shortest-path
   distance from `node` to any other node.
   Returns `nil` if `node` is absent or cannot reach all other nodes in `g`.
   Returns `zero` (default `0`) for a single-node graph.

   `opts`: `:zero` (0), `:add` (+), `:compare` (`compare`).
   Time complexity: O((V + E) log V)."
  ([g node] (eccentricity g node {}))
  ([g node opts]
   (when (model/has-node? g node)
     (let [n     (model/order g)
           zero  (get opts :zero 0)
           cmp   (get opts :compare compare)
           dists (dijkstra/single-source-distances g node opts)]
       (when (= (count dists) n)
         (reduce (fn [mx d] (if (pos? (cmp d mx)) d mx))
                 zero
                 (vals dists)))))))

(defn diameter
  "Computes the diameter of `g` — the maximum eccentricity over all nodes.
   Returns `nil` if `g` is empty or disconnected (not strongly connected for
   directed graphs).

   `opts`: `:zero`, `:add`, `:compare`.
   Time complexity: O(V * (V + E) log V)."
  ([g] (diameter g {}))
  ([g opts]
   (let [nodes (keys (:nodes g))
         cmp   (get opts :compare compare)]
     (when (seq nodes)
       (reduce (fn [mx u]
                 (if-let [ecc (eccentricity g u opts)]
                   (if (or (nil? mx) (pos? (cmp ecc mx))) ecc mx)
                   (reduced nil)))
               nil
               nodes)))))

(defn radius
  "Computes the radius of `g` — the minimum eccentricity over all nodes.
   Returns `nil` if `g` is empty or disconnected (not strongly connected for
   directed graphs).

   `opts`: `:zero`, `:add`, `:compare`.
   Time complexity: O(V * (V + E) log V)."
  ([g] (radius g {}))
  ([g opts]
   (let [nodes (keys (:nodes g))
         cmp   (get opts :compare compare)]
     (when (seq nodes)
       (reduce (fn [mn u]
                 (if-let [ecc (eccentricity g u opts)]
                   (if (or (nil? mn) (neg? (cmp ecc mn))) ecc mn)
                   (reduced nil)))
               nil
               nodes)))))

;; =============================================================================
;; Degree Assortativity (Newman)
;; =============================================================================

(defn assortativity
  "Computes Newman's degree assortativity coefficient `r` in `[-1.0, 1.0]`.
   Positive values indicate high-degree hubs tend to connect to high-degree hubs
   (assortative); negative values indicate hubs connect to leaves (disassortative).
   Returns `0.0` for empty, edgeless, or zero-variance (regular) graphs.

   Time complexity: O(V + E)."
  [g]
  (let [out-edges (:out-edges g)
        degs      (reduce-kv (fn [m u _] (assoc m u (double (count (get out-edges u)))))
                             {}
                             (:nodes g))
        [m sum-jk sum-j+k sum-j2+k2]
        (reduce-kv (fn [acc u nbrs]
                     (let [j (get degs u 0.0)]
                       (reduce-kv (fn [[mc sjk sjk+ sjk2] v _]
                                    (let [k (get degs v 0.0)]
                                      [(inc mc)
                                       (+ sjk (* j k))
                                       (+ sjk+ (+ j k))
                                       (+ sjk2 (+ (* j j) (* k k)))]))
                                  acc
                                  nbrs)))
                   [0 0.0 0.0 0.0]
                   out-edges)]
    (if (zero? m)
      0.0
      (let [mf    (double m)
            mean  (/ sum-j+k (* 2.0 mf))
            mean2 (* mean mean)
            num   (- (/ sum-jk mf) mean2)
            den   (- (/ sum-j2+k2 (* 2.0 mf)) mean2)]
        (if (> den 1e-12)
          (/ num den)
          0.0)))))

;; =============================================================================
;; Average Path Length & Efficiency Metrics
;; =============================================================================

(defn average-path-length
  "Computes the average shortest-path length over all ordered pairs of distinct
   nodes in `g`. Returns `nil` if `g` has fewer than 2 nodes or is disconnected.

   `opts`: `:zero`, `:add`, `:compare`, `:to-float`.
   Time complexity: O(V * (V + E) log V)."
  ([g] (average-path-length g {}))
  ([g opts]
   (let [nodes    (keys (:nodes g))
         n        (count nodes)
         to-float (get opts :to-float double)]
     (when (>= n 2)
       (let [total (reduce (fn [acc u]
                             (let [dists (dijkstra/single-source-distances g u opts)]
                               (if (< (count dists) n)
                                 (reduced nil)
                                 (reduce-kv (fn [s v d]
                                              (if (= v u) s (+ s (to-float d))))
                                            acc
                                            dists))))
                           0.0
                           nodes)]
         (when (some? total)
           (/ total (double (* n (dec n))))))))))

(defn efficiency
  "Computes pairwise efficiency `1.0 / d(u, v)` between `u` and `v`.
   Returns `0.0` when `u == v` or `v` is unreachable from `u`."
  ([g u v] (efficiency g u v {}))
  ([g u v opts]
   (if (= u v)
     0.0
     (let [to-float (get opts :to-float double)
           dists    (dijkstra/single-source-distances g u opts)]
       (if (contains? dists v)
         (safe-inv (get dists v) to-float)
         0.0)))))

(defn global-efficiency
  "Computes global efficiency of `g`: average of `1 / d(u, v)` over all
   `n * (n - 1)` ordered distinct node pairs. Well-defined on disconnected
   graphs (unreachable pairs contribute `0.0`). Returns `0.0` for `n <= 1`.

   Time complexity: O(V * (V + E) log V)."
  ([g] (global-efficiency g {}))
  ([g opts]
   (let [nodes    (keys (:nodes g))
         n        (count nodes)
         to-float (get opts :to-float double)]
     (if (<= n 1)
       0.0
       (let [total (reduce (fn [acc u]
                             (let [dists (dijkstra/single-source-distances g u opts)]
                               (reduce-kv (fn [s v d]
                                            (if (= v u) s (+ s (safe-inv d to-float))))
                                          acc
                                          dists)))
                           0.0
                           nodes)]
         (/ total (double (* n (dec n)))))))))

(defn local-efficiency
  "Computes local efficiency of `node` in `g` — the `global-efficiency` of the
   induced subgraph of `node`'s open neighborhood (neighbors excluding `node`).
   Returns `0.0` if `node` is absent or has fewer than 2 neighbors."
  ([g node] (local-efficiency g node {}))
  ([g node opts]
   (if-not (model/has-node? g node)
     0.0
     (let [nbrs (disj (set (if (model/undirected? g)
                             (keys (get-in g [:out-edges node]))
                             (concat (keys (get-in g [:out-edges node]))
                                     (keys (get-in g [:in-edges node])))))
                      node)]
       (if (< (count nbrs) 2)
         0.0
         (global-efficiency (tx/subgraph g nbrs) opts))))))

(defn average-local-efficiency
  "Computes the mean `local-efficiency` over all nodes in `g` (`0.0` if empty)."
  ([g] (average-local-efficiency g {}))
  ([g opts]
   (let [nodes (keys (:nodes g))
         n     (count nodes)]
     (if (zero? n)
       0.0
       (/ (reduce (fn [s u] (+ s (local-efficiency g u opts))) 0.0 nodes)
          (double n))))))

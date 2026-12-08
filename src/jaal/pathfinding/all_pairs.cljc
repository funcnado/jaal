(ns jaal.pathfinding.all-pairs
  "All-pairs shortest path algorithms:
   - `all-pairs-unweighted` (multi-source BFS): O(V * (V + E))
   - `floyd-warshall` (dense, supports negative weights): O(V^3)
   - `johnson` (sparse, supports negative weights): O(V^2 log V + V * E)
   - `distance-matrix` (subset of POIs via repeated Dijkstra/FW)"
  (:require [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.pathfinding.impl.bellman-ford :as bf]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]))

;; =============================================================================
;; All-Pairs Unweighted (Multi-Source BFS)
;; =============================================================================

(defn- bfs-distances
  [out-edges start]
  (loop [frontier (q/enqueue q/empty-queue [start 0])
         dists    {start 0}]
    (if-let [[[u d] rest-q] (q/dequeue frontier)]
      (let [nd (inc d)
            [q' ds']
            (reduce (fn [[q-acc ds] v]
                      (if (contains? ds v)
                        [q-acc ds]
                        [(q/enqueue q-acc [v nd]) (assoc ds v nd)]))
                    [rest-q dists]
                    (keys (get out-edges u)))]
        (recur q' ds'))
      dists)))

(defn all-pairs-unweighted
  "Computes unweighted shortest-path distances between all reachable node pairs
   using BFS from each node.
   Returns nested map `{u {v dist}}` (only reachable pairs included; `{u {u 0}}`).

   Time complexity: O(V * (V + E)). Space complexity: O(V^2)."
  [g]
  (let [out (:out-edges g)]
    (reduce (fn [acc u]
              (assoc acc u (bfs-distances out u)))
            {}
            (keys (:nodes g)))))

;; =============================================================================
;; Floyd-Warshall
;; =============================================================================

(defn floyd-warshall
  "Computes all-pairs shortest path distances using Floyd-Warshall, supporting
   negative edge weights and negative cycle detection.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{[u v] dist}` for all reachable pairs (including `[u u] => zero`),
   or `:negative-cycle` if any negative-weight cycle exists.

   Time complexity: O(V^3). Space complexity: O(V^2)."
  ([g]
   (floyd-warshall g {}))
  ([g opts]
   (let [zero  (get opts :zero 0)
         add   (get opts :add +)
         cmp   (get opts :compare compare)
         nodes (vec (keys (:nodes g)))
         out   (:out-edges g)
         ;; Initialize: [u u] -> zero, then relax direct edges (min with zero for negative self-loops)
         init0 (reduce (fn [m u] (assoc m [u u] zero)) {} nodes)
         init  (reduce-kv
                (fn [m u nbrs]
                  (reduce-kv (fn [m2 v w]
                               (let [prev (get m2 [u v] ::inf)]
                                 (if (or (= ::inf prev) (neg? (cmp w prev)))
                                   (assoc m2 [u v] w)
                                   m2)))
                             m
                             nbrs))
                init0
                out)
         final (reduce
                (fn [dist k]
                  ;; Collect nodes i with finite d[i,k] and j with finite d[k,j]
                  ;; to avoid unnecessary lookups on sparse graphs.
                  (let [in-k  (keep (fn [i]
                                      (let [dik (get dist [i k] ::inf)]
                                        (when (not= ::inf dik) [i dik])))
                                    nodes)
                        out-k (keep (fn [j]
                                      (let [dkj (get dist [k j] ::inf)]
                                        (when (not= ::inf dkj) [j dkj])))
                                    nodes)]
                    (reduce (fn [d1 [i dik]]
                              (reduce (fn [d2 [j dkj]]
                                        (let [cand (add dik dkj)
                                              cur  (get d2 [i j] ::inf)]
                                          (if (or (= ::inf cur) (neg? (cmp cand cur)))
                                            (assoc d2 [i j] cand)
                                            d2)))
                                      d1
                                      out-k))
                            dist
                            in-k)))
                init
                nodes)]
     (if (some (fn [u] (neg? (cmp (get final [u u] zero) zero))) nodes)
       :negative-cycle
       final))))

;; =============================================================================
;; Johnson's Algorithm
;; =============================================================================

(defn johnson
  "Computes all-pairs shortest path distances in sparse graphs with possible
   negative edge weights using Johnson's algorithm (Bellman-Ford reweighting
   followed by V runs of Dijkstra).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{[u v] dist}` for all reachable pairs, or `:negative-cycle` if any
   negative-weight cycle exists.

   Time complexity: O(V^2 log V + V * E). Space complexity: O(V^2)."
  ([g]
   (johnson g {}))
  ([g opts]
   (let [zero  (get opts :zero 0)
         add   (get opts :add +)
         sub   (get opts :subtract -)
         cmp   (get opts :compare compare)
         nodes (vec (keys (:nodes g)))]
     (if (empty? nodes)
       {}
       ;; Add virtual super-source ::super-source connected to all nodes with weight zero.
       ;; Must be directed so super-source has only outgoing edges.
       (let [dir-g     (if (model/directed? g)
                         g
                         (model/->Graph :directed (:nodes g) (:out-edges g) (:in-edges g)))
             augmented (reduce (fn [acc u]
                                 (model/add-edge acc ::super-source u zero))
                               (model/add-node dir-g ::super-source nil)
                               nodes)
             potentials (bf/single-source-distances augmented ::super-source
                                                    {:zero zero :add add :compare cmp})]
         (if (= :negative-cycle potentials)
           :negative-cycle
           (let [reweighted (reduce-kv
                             (fn [acc u nbrs]
                               (let [hu (get potentials u)]
                                 (reduce-kv (fn [a v w]
                                              (let [hv (get potentials v)
                                                    w' (sub (add w hu) hv)]
                                                (model/add-edge a u v w')))
                                            acc
                                            nbrs)))
                             (model/->Graph :directed (:nodes g) {} {})
                             (:out-edges g))]
             (reduce (fn [acc u]
                       (let [hu    (get potentials u)
                             dists (dijkstra/single-source-distances
                                    reweighted u {:zero zero :add add :compare cmp})]
                         (reduce-kv (fn [m v dv]
                                      (let [hv (get potentials v)]
                                        (assoc m [u v] (sub (add dv hv) hu))))
                                    acc
                                    dists)))
                     {}
                     nodes))))))))

;; =============================================================================
;; Distance Matrix (Points of Interest)
;; =============================================================================

(defn distance-matrix
  "Computes shortest-path distances between all pairs of `poi-nodes` (defaults
   to all nodes in `g`).

   Automatically runs Dijkstra per POI for non-negative edge weights (faster
   when `|poi-nodes| << V`), or delegates to `floyd-warshall` if negative weights
   are present.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{[u v] dist}` for reachable POI pairs, or `:negative-cycle`."
  ([g]
   (distance-matrix g (keys (:nodes g)) {}))
  ([g poi-nodes]
   (distance-matrix g poi-nodes {}))
  ([g poi-nodes opts]
   (let [zero    (get opts :zero 0)
         cmp     (get opts :compare compare)
         pois    (filterv #(model/has-node? g %) (distinct poi-nodes))
         poi-set (set pois)
         has-neg (boolean
                  (some (fn [[_ nbrs]]
                          (some #(neg? (cmp % zero)) (vals nbrs)))
                        (:out-edges g)))]
     (if has-neg
       (let [fw (floyd-warshall g opts)]
         (if (= :negative-cycle fw)
           :negative-cycle
           (reduce-kv (fn [acc [u v] d]
                        (if (and (contains? poi-set u) (contains? poi-set v))
                          (assoc acc [u v] d)
                          acc))
                      {}
                      fw)))
       (reduce (fn [acc u]
                 (let [dists (dijkstra/single-source-distances g u opts)]
                   (reduce (fn [m v]
                             (let [d (get dists v ::inf)]
                               (if (= ::inf d) m (assoc m [u v] d))))
                           acc
                           pois)))
               {}
               pois)))))

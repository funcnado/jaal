(ns jaal.pathfinding.disjoint
  "Suurballe's algorithm for finding two edge-disjoint shortest paths of minimum
   total cost between a source and target node (non-negative weights).

   Time complexity: O((V + E) log V). Space complexity: O(V)."
  (:require [jaal.model :as model]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]
            [jaal.pathfinding.path :as path]))

(defn- to-directed-weighted
  [g weight-fn]
  (let [g0 (model/->Graph :directed (:nodes g) {} {})]
    (reduce-kv (fn [acc u nbrs]
                 (reduce-kv (fn [a v w]
                              (model/add-edge a u v (weight-fn w)))
                            acc
                            nbrs))
               g0
               (:out-edges g))))

(defn- trace-paths
  [s-edges from to adj]
  (first
   (reduce (fn [[paths cur-adj] [_ next-node]]
             (loop [curr next-node
                    a    cur-adj
                    acc  [from]]
               (if (= curr to)
                 [(conj paths (conj acc to)) a]
                 (let [[nxt & more] (get a curr)
                       a'           (if (seq more) (assoc a curr more) (dissoc a curr))]
                   (recur nxt a' (conj acc curr))))))
           [[] adj]
           s-edges)))

(defn suurballe
  "Finds two edge-disjoint paths of minimum total weight from `from` to `to`
   in `g` (directed or undirected, non-negative weights) using Suurballe's
   algorithm.

   `opts` (optional map):
   - `:zero`      — weight identity (default `0`)
   - `:add`       — weight addition (default `+`)
   - `:subtract`  — weight subtraction (default `-`)
   - `:compare`   — 3-way weight comparator (default `compare`)
   - `:weight-fn` — weight extractor for edge data (default #(if (nil? %) 1 %))

   Returns `[path1 path2]` sorted by weight, or `nil` if fewer than two
   edge-disjoint paths exist."
  ([g from to]
   (suurballe g from to {}))
  ([g from to opts]
   (when (and (not= from to) (model/has-node? g from) (model/has-node? g to))
     (let [zero      (get opts :zero 0)
           add       (get opts :add +)
           sub       (get opts :subtract -)
           cmp       (get opts :compare compare)
           weight-fn (get opts :weight-fn #(if (nil? %) 1 %))
           d-opts    {:zero zero :add add :compare cmp}
           dir-g     (to-directed-weighted g weight-fn)]
       (when-let [p1 (dijkstra/shortest-path dir-g from to d-opts)]
         (let [nodes1   (:nodes p1)
               dists    (dijkstra/single-source-distances dir-g from d-opts)
               p1-edges (set (map vec (partition 2 1 nodes1)))
               ;; Build residual graph G' with reduced non-negative costs:
               ;; w'(u, v) = w(u, v) - d(s, v) + d(s, u)
               g-prime0 (model/->Graph :directed (:nodes dir-g) {} {})
               g-prime1 (reduce-kv
                         (fn [acc u nbrs]
                           (let [du (get dists u ::inf)]
                             (if (= ::inf du)
                               acc
                               (reduce-kv
                                (fn [a v w]
                                  (let [dv (get dists v ::inf)]
                                    (if (or (= ::inf dv) (contains? p1-edges [u v]))
                                      a
                                      (model/add-edge a u v (add (sub w dv) du)))))
                                acc
                                nbrs))))
                         g-prime0
                         (:out-edges dir-g))
               ;; Reverse edges of P1 with weight 0
               g-prime  (reduce (fn [acc [u v]]
                                  (-> acc
                                      (model/remove-edge u v)
                                      (model/add-edge v u zero)))
                                g-prime1
                                p1-edges)]
           (when-let [p2 (dijkstra/shortest-path g-prime from to d-opts)]
             (let [e1         (mapv vec (partition 2 1 nodes1))
                   e2         (mapv vec (partition 2 1 (:nodes p2)))
                   e1-set     (set e1)
                   e2-set     (set e2)
                   ;; Cancel antiparallel edges shared in opposite directions
                   kept       (concat
                               (remove (fn [[u v]] (contains? e2-set [v u])) e1)
                               (remove (fn [[u v]] (contains? e1-set [v u])) e2))
                   s-edges    (filter #(= from (first %)) kept)
                   other-edges (remove #(= from (first %)) kept)]
               (when (>= (count s-edges) 2)
                 (let [adj     (reduce (fn [acc [u v]] (update acc u conj v)) {} other-edges)
                       traced  (trace-paths s-edges from to adj)
                       paths   (map (fn [ns-vec]
                                      (let [w (reduce (fn [acc [u v]]
                                                        (add acc (weight-fn (model/edge-data g u v))))
                                                      zero
                                                      (partition 2 1 ns-vec))]
                                        (path/make-path ns-vec w)))
                                    traced)]
                   (vec (sort-by :weight cmp paths))))))))))))

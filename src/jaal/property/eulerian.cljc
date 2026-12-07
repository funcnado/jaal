(ns jaal.property.eulerian
  "Eulerian circuit and path checks and construction via iterative Hierholzer's
   algorithm for both undirected and directed graphs."
  (:require [jaal.connectivity :as conn]
            [jaal.model :as model]))

(defn- undirected-degree
  "Undirected vertex degree where a self-loop contributes 2."
  [g u]
  (let [nbrs (get-in g [:out-edges u])]
    (+ (count nbrs) (if (contains? nbrs u) 1 0))))

(defn- non-isolated-connected?
  "True if all vertices incident to at least one edge lie in at most one
   weakly connected component."
  [g]
  (let [comps (if (model/undirected? g)
                (conn/connected-components g)
                (conn/weakly-connected-components g))
        non-iso (filter (fn [comp]
                          (some (fn [u]
                                  (or (pos? (model/out-degree g u))
                                      (pos? (model/in-degree g u))))
                                comp))
                        comps)]
    (<= (count non-iso) 1)))

(defn has-eulerian-circuit?
  "Returns `true` if `g` contains an Eulerian circuit (a closed walk using every
   edge exactly once). Returns `false` for an empty graph.

   - Undirected: all vertices have even degree and non-isolated vertices are connected.
   - Directed: `in-degree == out-degree` for all vertices and non-isolated vertices
     are in a single weakly connected component (hence strongly connected).

   Time complexity: O(V + E)."
  [g]
  (let [nodes (keys (:nodes g))]
    (if (empty? nodes)
      false
      (and (if (model/undirected? g)
             (every? #(even? (undirected-degree g %)) nodes)
             (every? #(= (model/in-degree g %) (model/out-degree g %)) nodes))
           (non-isolated-connected? g)))))

(defn has-eulerian-path?
  "Returns `true` if `g` contains an Eulerian path (a walk using every edge
   exactly once). Returns `false` for an empty graph.

   - Undirected: 0 or 2 vertices of odd degree, non-isolated vertices connected.
   - Directed: either all balanced, or exactly one vertex with `out - in = 1`
     and one with `in - out = 1`, all others balanced, and non-isolated connected.

   Time complexity: O(V + E)."
  [g]
  (let [nodes (keys (:nodes g))]
    (if (empty? nodes)
      false
      (and (if (model/undirected? g)
             (let [odd-cnt (count (filter #(odd? (undirected-degree g %)) nodes))]
               (or (zero? odd-cnt) (= 2 odd-cnt)))
             (let [[starts ends ok?]
                   (reduce (fn [[s e ok] u]
                             (if-not ok
                               (reduced [s e false])
                               (let [diff (- (model/out-degree g u) (model/in-degree g u))]
                                 (cond
                                   (zero? diff) [s e true]
                                   (= 1 diff)   [(inc s) e (<= s 0)]
                                   (= -1 diff)  [s (inc e) (<= e 0)]
                                   :else        (reduced [s e false])))))
                           [0 0 true]
                           nodes)]
               (and ok? (= starts ends))))
           (non-isolated-connected? g)))))

(defn- hierholzer
  "Iterative stack-based Hierholzer's algorithm starting at `start`."
  [g start]
  (let [undir? (model/undirected? g)
        ;; Mutable-style adjacency stacks & remaining edge counts
        adj0   (reduce-kv (fn [m u nbrs] (assoc m u (vec (keys nbrs))))
                          {}
                          (:out-edges g))
        cnts0  (reduce-kv (fn [m u nbrs]
                            (reduce-kv (fn [acc v _]
                                         (update acc [u v] (fnil inc 0)))
                                       m
                                       nbrs))
                          {}
                          (:out-edges g))]
    (loop [stack   [start]
           adj     adj0
           cnts    cnts0
           circuit ()]
      (if (empty? stack)
        (vec circuit)
        (let [u    (peek stack)
              nbrs (get adj u [])]
          ;; Pop next unused edge from u
          (let [[nxt nbrs' cnts']
                (loop [ns nbrs]
                  (if (empty? ns)
                    [nil [] cnts]
                    (let [v   (peek ns)
                          ns' (pop ns)
                          c   (get cnts [u v] 0)]
                      (if (pos? c)
                        (let [c1 (update cnts [u v] dec)
                              c2 (if (and undir? (not= u v))
                                   (update c1 [v u] dec)
                                   c1)]
                          [v ns' c2])
                        (recur ns')))))]
            (if (some? nxt)
              (recur (conj stack nxt) (assoc adj u nbrs') cnts' circuit)
              (recur (pop stack) (assoc adj u nbrs') cnts' (conj circuit u)))))))))

(defn- find-circuit-start
  [g]
  (let [nodes (keys (:nodes g))]
    (or (some (fn [u] (when (pos? (model/out-degree g u)) u)) nodes)
        (first nodes))))

(defn- find-path-start
  [g]
  (let [nodes (keys (:nodes g))]
    (if (model/undirected? g)
      (or (some (fn [u] (when (odd? (undirected-degree g u)) u)) nodes)
          (find-circuit-start g))
      (or (some (fn [u] (when (= 1 (- (model/out-degree g u) (model/in-degree g u))) u)) nodes)
          (find-circuit-start g)))))

(defn eulerian-circuit
  "Finds an Eulerian circuit in `g` using iterative Hierholzer's algorithm.
   Returns a vector of node IDs `[v0 v1 ... v0]`, or `nil` if no circuit exists.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (when (has-eulerian-circuit? g)
    (hierholzer g (find-circuit-start g))))

(defn eulerian-path
  "Finds an Eulerian path in `g` using iterative Hierholzer's algorithm.
   Returns a vector of node IDs `[v0 v1 ... vk]`, or `nil` if no path exists.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (when (has-eulerian-path? g)
    (hierholzer g (find-path-start g))))

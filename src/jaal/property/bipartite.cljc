(ns jaal.property.bipartite
  "Bipartite graph detection, 2-coloring, and vertex partitioning.

   Works on both undirected and directed graphs (treating directed edges as
   undirected adjacency constraints for 2-colorability)."
  (:refer-clojure :exclude [partition])
  (:require [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defn- undirected-neighbors
  [g u]
  (if (= :undirected (:kind g))
    (keys (get-in g [:out-edges u]))
    (concat (keys (get-in g [:out-edges u]))
            (keys (get-in g [:in-edges u])))))

(defn coloring
  "Computes a 2-coloring `{node 0|1}` of `g` via BFS, or returns `nil` if `g`
   is not bipartite (contains an odd cycle or self-loop).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (model/ensure-graph! g "bipartite/coloring")
  (loop [remaining (keys (:nodes g))
         colors    {}]
    (if-let [start (first remaining)]
      (if (contains? colors start)
        (recur (rest remaining) colors)
        (when-let [comp-colors
                   (loop [frontier (q/enqueue q/empty-queue start)
                          cols     (assoc colors start 0)]
                     (if-let [[u rest-q] (q/dequeue frontier)]
                       (let [cu  (get cols u)
                             ncu (- 1 cu)
                             [q' c' ok?]
                             (reduce (fn [[qa ca ok] v]
                                       (if-not ok
                                         (reduced [qa ca false])
                                         (if (contains? ca v)
                                           (if (= (get ca v) cu)
                                             (reduced [qa ca false])
                                             [qa ca true])
                                           [(q/enqueue qa v) (assoc ca v ncu) true])))
                                     [rest-q cols true]
                                     (undirected-neighbors g u))]
                         (when ok?
                           (recur q' c')))
                       cols))]
          (recur (rest remaining) comp-colors)))
      colors)))

(defn partition
  "Partitions a bipartite graph `g` into `{:left #{...} :right #{...}}`, or
   returns `nil` if `g` is not bipartite.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (when-let [cols (coloring g)]
    (reduce-kv (fn [acc u c]
                 (if (zero? c)
                   (update acc :left conj u)
                   (update acc :right conj u)))
               {:left #{} :right #{}}
               cols)))

(defn bipartite?
  "Returns `true` if `g` is bipartite (2-colorable, no odd cycles or self-loops).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (some? (coloring g)))

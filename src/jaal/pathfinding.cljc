(ns jaal.pathfinding
  "Unified entry point for shortest-path, all-pairs, k-shortest, disjoint-path,
   LCA, Brandes, and Chinese Postman algorithms."
  (:require [jaal.pathfinding.a-star :as a-star]
            [jaal.pathfinding.all-pairs :as all-pairs]
            [jaal.pathfinding.bellman-ford :as bf]
            [jaal.pathfinding.bidirectional :as bidir]
            [jaal.pathfinding.brandes :as brandes]
            [jaal.pathfinding.chinese-postman :as cpp]
            [jaal.pathfinding.dijkstra :as dijkstra]
            [jaal.pathfinding.disjoint :as disjoint]
            [jaal.pathfinding.lca :as lca-ns]
            [jaal.pathfinding.path :as path]
            [jaal.pathfinding.yen :as yen]
            [jaal.traversal :as traversal]))

;; Unweighted shortest paths
(defn shortest-path-unweighted
  "Finds the shortest unweighted path from `from` to `to` using BFS (no heap).
   Returns `{:nodes [from ... to], :weight hop-count}`, or `nil` if unreachable."
  [g from to]
  (when-let [nodes (traversal/find-path g from to)]
    (path/make-path nodes (dec (count nodes)))))

(def all-pairs-unweighted all-pairs/all-pairs-unweighted)

;; Single-source & heuristic shortest paths
(def dijkstra dijkstra/shortest-path)
(def single-source-distances dijkstra/single-source-distances)
(def widest-path dijkstra/widest-path)
(def a-star a-star/shortest-path)
(def bidirectional-bfs bidir/shortest-path-unweighted)
(def bidirectional-dijkstra bidir/shortest-path)
(def bellman-ford bf/shortest-path)
(def negative-cycle? bf/negative-cycle?)

;; All-pairs & matrices
(def floyd-warshall all-pairs/floyd-warshall)
(def johnson all-pairs/johnson)
(def distance-matrix all-pairs/distance-matrix)

;; K-shortest, disjoint, Brandes, LCA & Chinese Postman
(def k-shortest-paths yen/k-shortest-paths)
(def suurballe disjoint/suurballe)
(def brandes-discovery brandes/discovery)
(def lca-preprocess lca-ns/preprocess)
(def lca lca-ns/lca)
(def tree-distance lca-ns/tree-distance)
(def chinese-postman cpp/chinese-postman)

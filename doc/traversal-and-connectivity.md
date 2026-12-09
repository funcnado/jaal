# Traversal, Connectivity & Spanning Trees

## Traversals & Stateful `fold-walk`

`jaal.traversal` provides BFS, DFS, priority-guided best-first walks, random walks, topological sorting, and a unified `fold-walk` primitive that lets you prune branches (`:stop`) or short-circuit early (`:halt`) while receiving `{:depth :parent}` metadata:

```clojure
(require '[jaal.core :as jaal]
         '[jaal.traversal :as trav])

(def tree
  (jaal/from-edges :directed
                   [[:a :b] [:a :c] [:b :d] [:b :e] [:c :f] [:d :g]]))

(trav/bfs tree :a)
;; => [:a :b :c :d :e :f :g]

(trav/find-path tree :a :g)
;; => [:a :b :d :g]

;; Collect all nodes within depth 2, pruning deeper branches with :stop
(trav/fold-walk tree :a []
                (fn [acc node {:keys [depth]}]
                  (if (>= depth 2)
                    [:stop (conj acc node)]
                    [:continue (conj acc node)])))
;; => [:a :b :c :d :e :f]
```

## Implicit State-Space Search

When the graph is too large to materialize up front (puzzles, game states, generated transitions), use `jaal.traversal.implicit` by supplying a `(successors-fn state)` function directly:

```clojure
(require '[jaal.traversal.implicit :as imp])

;; Shortest sequence of +1 or *2 operations from 1 to 15
(imp/find-path 1
               (fn [n] (filter #(<= % 15) [(inc n) (* 2 n)]))
               #(= % 15))
;; => [1 2 3 6 7 14 15]
```

Implicit weighted search is also available via `jaal.pathfinding/implicit-dijkstra` and `jaal.pathfinding/implicit-a-star`.

## Connectivity, SCCs, Bridges & K-Core

`jaal.connectivity` covers component decomposition, cut edges/vertices, k-core peeling, and reachability counts:

```clojure
(require '[jaal.connectivity :as conn])

;; Strongly connected components (Tarjan or Kosaraju)
(def scc-g
  (jaal/from-edges :directed [[:a :b] [:b :a] [:b :c] [:c :d] [:d :c]]))

(conn/tarjan scc-g)
;; => [[:d :c] [:b :a]]  (reverse topological order of condensation DAG)

;; Collapse each SCC into a vertex of a jaal.dag/DAG
(let [{:keys [dag node->scc]} (conn/condensation scc-g)]
  [(jaal.dag/order dag) (jaal.dag/edge-count dag)])
;; => [2 1]

;; Bridges, articulation points, biconnected components & block-cut tree
(def net
  (jaal/from-edges :undirected
                   [[:a :b] [:b :c] [:c :a] [:c :d] [:d :e] [:e :f] [:f :d]]))

(conn/bridges-and-articulation-points net)
;; => {:bridges [[:c :d]], :articulation-points #{:c :d}}

(set (conn/biconnected-components net))
;; => #{#{:a :b :c} #{:c :d} #{:d :e :f}}

(:cut-vertices (conn/block-cut-tree net))
;; => #{:c :d}

;; K-core decomposition & degeneracy
(conn/degeneracy net)          ;; => 2
(conn/core-numbers net)        ;; => {:a 2, :b 2, :c 2, :d 2, :e 2, :f 2}

;; Exact and HyperLogLog-estimated reachability counts
(conn/reachability-counts scc-g :descendants)
;; => {:a 3, :b 3, :c 1, :d 1}
(conn/reachability-counts-estimate scc-g :descendants)
```

## Minimum, Maximum, Directed & Uniform Spanning Trees

`jaal.mst` supports Kruskal's, Prim's, and Borůvka's MST (and spanning forests on disconnected graphs), maximum spanning trees, Chu-Liu/Edmonds directed minimum spanning arborescences, and Wilson's uniform random spanning trees:

```clojure
(require '[jaal.mst :as mst])

(def cables
  (jaal/from-edges :undirected
                   [[:a :b 4] [:a :c 2] [:b :c 1] [:b :d 5] [:c :d 8] [:c :e 10] [:d :e 2]]))

(:total-weight (mst/kruskal cables))              ;; => 10
(:total-weight (mst/prim cables {:from :a}))      ;; => 10
(:total-weight (mst/boruvka cables))              ;; => 10
(:total-weight (mst/maximum-spanning-tree cables)) ;; => 27

;; Directed Minimum Spanning Arborescence (Chu-Liu / Edmonds)
(def broadcast
  (jaal/from-edges :directed
                   [[:root :a 5] [:root :b 9] [:a :b 2] [:b :c 3] [:a :c 8]]))

(mst/minimum-arborescence broadcast :root)
;; => {:edges [{:from :root, :to :a, :weight 5}
;;             {:from :a, :to :b, :weight 2}
;;             {:from :b, :to :c, :weight 3}],
;;     :total-weight 10, :root :root, :algorithm :edmonds}

;; Uniform random spanning tree (Wilson's loop-erased random walk)
(mst/uniform-spanning-tree cables {:seed 42})
```

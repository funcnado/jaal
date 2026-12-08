# Pathfinding, Custom Weights, Flow & Matching

## Choosing a Pathfinding Algorithm

All pathfinding algorithms are re-exported from `jaal.pathfinding`:

| Scenario | Function | Notes |
| :--- | :--- | :--- |
| Unweighted shortest path | `shortest-path-unweighted` | Plain BFS, O(V + E) |
| Non-negative weights | `dijkstra`, `bidirectional-dijkstra` | Pairing-heap priority queue |
| Heuristic search | `a-star` | Admissible heuristic `(fn [u target])` |
| Negative weights / cycle check | `bellman-ford`, `negative-cycle?` | Detects negative cycles |
| All-pairs shortest paths | `floyd-warshall`, `johnson`, `distance-matrix` | Dense vs sparse all-pairs |
| Multiple / diverse routes | `k-shortest-paths` (Yen), `suurballe` | K loopless or edge-disjoint paths |
| Bottleneck capacity | `widest-path` | Max-min edge capacity path |
| Trees | `lca-preprocess`, `lca`, `tree-distance` | O(log V) binary lifting |
| Eulerian tour with minimum duplication | `chinese-postman` | Undirected weighted postman tour |

```clojure
(require '[jaal.core :as jaal]
         '[jaal.pathfinding :as pf])

(def road
  (jaal/from-edges :directed
                   [[:a :b 4] [:a :c 2] [:c :b 1] [:b :d 5] [:c :d 10]]))

(pf/dijkstra road :a :d)
;; => {:nodes [:a :c :b :d], :weight 8}

(pf/k-shortest-paths road :a :d 2)
;; => [{:nodes [:a :c :b :d], :weight 8}
;;     {:nodes [:a :b :d], :weight 9}]
```

## Custom Weight Algebras

Shortest-path and max-flow routines accept optional algebraic operations (`:zero`, `:add`, `:subtract`, `:compare`) so edge weights do not have to be bare numbers:

```clojure
(def net
  (jaal/from-edges :directed
                   [[:a :b {:ms 10 :hops 1}]
                    [:b :c {:ms 15 :hops 1}]
                    [:a :c {:ms 30 :hops 1}]]))

(pf/dijkstra net :a :c
             {:zero    {:ms 0 :hops 0}
              :add     (fn [x y] {:ms (+ (:ms x) (:ms y))
                                  :hops (+ (:hops x) (:hops y))})
              :compare (fn [x y] (compare [(:ms x) (:hops x)]
                                          [(:ms y) (:hops y)]))})
;; => {:nodes [:a :b :c], :weight {:ms 25, :hops 2}}
```

## Network Flow & Cuts

`jaal.flow` exposes maximum flow (`dinic`, `edmonds-karp`, `push-relabel`), s-t and global minimum cuts (`s-t-min-cut`, `stoer-wagner`, `karger-stein`, `gomory-hu-tree`), and minimum-cost flow (`successive-shortest-path`, `network-simplex`):

```clojure
(require '[jaal.flow :as flow])

(def cap
  (jaal/from-edges :directed
                   [[:s :a 10] [:s :b 5] [:a :b 15] [:a :t 10] [:b :t 10]]))

(def res (flow/max-flow cap :s :t {:algorithm :dinic}))
(:max-flow res)         ;; => 15
(flow/extract-min-cut res)
;; => {:cut-value 15, :source-side #{:s}, :sink-side #{:a :b :t}}
```

## Matching

`jaal.matching` covers bipartite, weighted, general, and stable matching:

* `hopcroft-karp` — O(E √V) maximum cardinality bipartite matching
* `hungarian` — exact minimum-weight assignment on cost matrices
* `blossom` — Edmonds' blossom algorithm for general (non-bipartite) graphs
* `gale-shapley` — deferred-acceptance stable matching

```clojure
(require '[jaal.matching :as matching])

(def jobs (jaal/from-edges :undirected [[:alice :eng] [:alice :ops] [:bob :eng]]))
(:size (matching/hopcroft-karp jobs))
;; => 2
```

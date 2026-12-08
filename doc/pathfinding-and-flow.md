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

### All-Pairs Min-Cuts with Gomory-Hu Trees

For undirected weighted graphs, `gomory-hu-tree` precomputes a cut tree in `V - 1` max-flow calls so any pair's exact minimum cut can be queried via `min-cut-query`:

```clojure
(def mesh
  (jaal/from-edges :undirected
                   [[:a :b 4] [:a :c 2] [:b :c 1] [:b :d 5] [:c :d 3]]))

(def cut-tree (flow/gomory-hu-tree mesh))
(flow/min-cut-query cut-tree :a :d) ;; => 6
(flow/min-cut-query cut-tree :b :c) ;; => 6
```

### Minimum-Cost Flow

`successive-shortest-path` and `network-simplex` route supply to demand at minimum total cost. Negative node demand denotes **supply**, positive denotes **demand**, and each edge carries `{:capacity c :cost k}`:

```clojure
(def supply-net
  (-> (jaal/directed)
      (jaal/add-node :factory -10)
      (jaal/add-node :hub 0)
      (jaal/add-node :store 10)
      (jaal/add-edges [[:factory :hub {:capacity 6 :cost 2}]
                       [:hub :store {:capacity 6 :cost 1}]
                       [:factory :store {:capacity 10 :cost 5}]])))

(flow/successive-shortest-path supply-net)
;; => {:cost 38, :flows {[:factory :hub] 6, [:hub :store] 6, [:factory :store] 4}}

(flow/network-simplex supply-net)
;; => {:cost 38, :flows {[:factory :hub] 6, [:hub :store] 6, [:factory :store] 4}}
```

## Matching

`jaal.matching` covers bipartite, weighted, general, and stable matching:

* `hopcroft-karp` — O(E √V) maximum cardinality bipartite matching
* `hungarian` — exact minimum-weight assignment on cost matrices
* `blossom` — Edmonds' blossom algorithm for general (non-bipartite) graphs
* `gale-shapley` — proposer-optimal deferred-acceptance stable matching

```clojure
(require '[jaal.matching :as matching])

;; Bipartite matching (Hopcroft-Karp)
(def jobs (jaal/from-edges :undirected [[:alice :eng] [:alice :ops] [:bob :eng]]))
(:size (matching/hopcroft-karp jobs))
;; => 2

;; General non-bipartite matching (Edmonds' Blossom on a 5-cycle + chord)
(def odd-g (jaal/from-edges :undirected [[0 1] [1 2] [2 3] [3 4] [4 0] [4 5]]))
(:size (matching/blossom odd-g))
;; => 3

;; Stable matching (Gale-Shapley)
(matching/gale-shapley
 {:a [:x :y] :b [:x :y]}
 {:x [:b :a] :y [:a :b]})
;; => {:matches {:b :x, :a :y}, :reverse {:x :b, :y :a}}
```

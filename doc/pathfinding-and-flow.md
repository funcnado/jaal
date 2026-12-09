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
| Multiple / diverse routes | `k-shortest-paths` (Yen), `all-shortest-paths`, `all-simple-paths`, `suurballe` | K-shortest, all tied shortest, bounded simple, or edge-disjoint paths |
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

(pf/all-simple-paths road :a :d {:max-depth 3})
;; => [[:a :b :d] [:a :c :b :d] [:a :c :d]]
```

## Custom Weight Algebras (Semiring Options)

Most graph libraries hard-code numeric weights (`0`, `+`, `<`), forcing you to flatten rich domain costs into a single float or rewrite Dijkstra for every new optimization objective.

Shortest-path relaxation, however, only needs a small algebraic structure—a **path semiring** (ordered monoid) over whatever weight type your edges carry. Rather than introducing protocols or wrapper types, Jaal's pathfinding routines accept plain Clojure functions in an optional `opts` map:

| Option | Default | Semiring Role |
| :--- | :--- | :--- |
| `:zero` | `0` | Identity weight of a zero-edge path (distance from a node to itself) |
| `:add` | `+` | Combines consecutive edge weights along a path (semiring `⊗`) |
| `:compare` | `compare` | 3-way comparator choosing the better of two candidate paths; negative means *better* (induces semiring `⊕`) |
| `:subtract` | `-` | Inverse of `:add`; used only by algorithms that reweight edges via vertex potentials (`johnson`, `suurballe`) or residual capacities (`jaal.flow`) |

**Why this matters:** the exact same `dijkstra`, `a-star`, `bellman-ford`, `floyd-warshall`, `johnson`, `k-shortest-paths`, and `suurballe` implementations can optimize latency-plus-hop tuples, path reliability, exact financial decimals, or custom domain maps—without copying the graph or rewriting the algorithm.

### Common Semiring Recipes

| Problem | `:zero` | `:add` | `:compare` |
| :--- | :--- | :--- | :--- |
| **Shortest path** *(min-plus / tropical, default)* | `0` | `+` | `compare` |
| **Most reliable path** *(max-product, probabilities in `(0, 1]`)* | `1.0` | `*` | `#(compare %2 %1)` |
| **Multi-criteria / lexicographic** *(e.g. latency, then hops)* | `{:ms 0 :hops 0}` | field-wise `+` | tuple `compare` |
| **Exact decimal / monetary cost** *(no float drift)* | `0M` | `+` | `compare` |
| **Widest / bottleneck path** *(max-min; also built in as `widest-path`)* | `##Inf` | `min` | `#(compare %2 %1)` |

### Example: Multi-Criteria (Lexicographic) Routing

Keep structured maps directly on edges and break latency ties by hop count:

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

### Example: Most Reliable Path (Max-Product Semiring)

When edges hold independent link-success probabilities in `(0, 1]`, multiplying weights along a path and reversing `compare` finds the highest-reliability route—using standard `dijkstra`:

```clojure
(def links
  (jaal/from-edges :directed
                   [[:a :b 0.9]
                    [:b :c 0.9]
                    [:a :c 0.75]]))

(pf/dijkstra links :a :c
             {:zero    1.0
              :add     *
              :compare #(compare %2 %1)})
;; => {:nodes [:a :b :c], :weight 0.81}
```

### Laws to Keep in Mind

* **Identity & associativity:** `(add zero w)` should equal `w`, and `:add` should be associative.
* **Monotonicity for Dijkstra / A\*:** Extending a path must never produce a *better* weight than its prefix under `:compare` (e.g., non-negative numbers for `+`, or probabilities `<= 1` for `*` with reversed `compare`). When an edge can improve a path (such as negative weights under `+`), use `bellman-ford`, `floyd-warshall`, or `johnson` instead.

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

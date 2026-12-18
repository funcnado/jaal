# Centrality, Health, Communities & Approximation

## Choosing a Centrality Measure

`jaal.centrality` computes node (and edge) importance scores as `{node score}` maps:

| Measure | Function | What It Captures |
| :--- | :--- | :--- |
| Local connectivity | `degree`, `degree-total` | Normalized in/out/total degree (`:mode` `:total`, `:in`, `:out`) |
| Distance to everyone | `closeness`, `harmonic` | Inverse shortest-path distance (`harmonic` handles disconnected graphs natively; `closeness` supports `:wf-improved?`) |
| Gatekeepers & bridges | `betweenness`, `edge-betweenness` | Fraction of shortest paths passing through a node or edge (Brandes) |
| Link flow & hubs | `pagerank`, `personalized-pagerank`, `hits` | Dangling-aware stationary/personalized random-walk rank; Kleinberg `{:hubs :authorities}` |
| Spectral influence | `eigenvector`, `katz`, `alpha` | Recursive neighbor influence (with optional attenuation `:alpha` / `:beta`) |

```clojure
(require '[jaal.centrality :as cent]
         '[jaal.generator.classic :as classic])

(def barbell (classic/barbell 6 2))

;; Gatekeeper bridge nodes score highest on betweenness
(->> (cent/betweenness barbell)
     (sort-by val >)
     (take 4)
     (map first)
     set)
;; => #{5 6 7 8}

;; PageRank sums to ~1.0 across all vertices
(cent/pagerank barbell {:damping 0.85})
(cent/personalized-pagerank barbell #{0})
```

## Graph Health & Efficiency Metrics

`jaal.health` summarizes global network structure:

```clojure
(require '[jaal.health :as health])

(health/diameter barbell)          ;; => 5
(health/radius barbell)            ;; => 3
(health/eccentricity barbell 0)    ;; => 5
(health/center barbell)            ;; => #{6 7}
(health/periphery barbell)         ;; => #{0 1 2 3 4 9 10 11 12 13}
(health/pseudo-periphery barbell)
(health/assortativity barbell)     ;; Newman's degree assortativity in [-1.0, 1.0]
(health/average-path-length barbell)
(health/global-efficiency barbell)
```

## Choosing a Community Detection Algorithm

All community detection algorithms, metrics, and partition helpers are exposed from `jaal.community`:

| Need | Function | Notes |
| :--- | :--- | :--- |
| General-purpose default | `leiden` | Guarantees internally connected communities; also `leiden-hierarchical` |
| Classic modularity optimization | `louvain` | Fast hierarchical modularity; also `louvain-hierarchical` |
| Near-linear speed on large graphs | `label-propagation` | Asynchronous randomized propagation (`:seed` supported) |
| Random-walk / flow structure | `walktrap`, `infomap` | Short random walks (Ward merging) or Map Equation code length `L(M)` |
| Small-graph divisive dendrogram | `girvan-newman` | Iterative edge-betweenness removal; also `girvan-newman-hierarchical` |
| Overlapping communities | `clique-percolation` | k-clique percolation (`:k 3` default) + `overlapping->partition` |
| Exact target count `k` | `fluid-communities` | Asynchronous density propagation for fixed `:k` |
| Around specific seed nodes | `local-community` | Greedy local fitness expansion without scanning the whole graph |

Every disjoint detector returns a normalized partition map `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`:

```clojure
(require '[jaal.community :as comm])

(def p-leiden  (comm/leiden barbell {:seed 42}))
(def p-louvain (comm/louvain barbell {:seed 42}))

(comm/sizes p-leiden)               ;; community ID -> node count
(comm/for-node p-leiden 0)          ;; community ID of node 0
(comm/largest p-leiden)             ;; node set of largest community

;; Evaluate quality & compare two partitions
(comm/modularity barbell p-leiden)  ;; Newman-Girvan Q
(comm/nmi p-leiden p-louvain)       ;; Normalized Mutual Information in [0.0, 1.0]

;; Triangles & clustering
(comm/count-triangles barbell)      ;; => 40
(comm/transitivity barbell)
(comm/average-clustering-coefficient barbell)
```

## Approximation Algorithms for Large Graphs

When exact all-pairs metrics (`health/diameter`, `cent/betweenness`, `cent/closeness`) or NP-hard problems become too expensive on large networks, `jaal.approximate` provides seeded randomized and heuristic alternatives:

```clojure
(require '[jaal.approximate :as approx]
         '[jaal.generator.random :as rng-gen])

(def big (rng-gen/barabasi-albert 500 3 {:seed 42}))

(approx/diameter big {:sweeps 6 :seed 42})         ;; multi-sweep lower bound
(approx/betweenness big {:samples 32 :seed 42})    ;; sampled Brandes
(approx/closeness big {:samples 32 :seed 42})      ;; Eppstein-Wang pivot sampling
(approx/transitivity big {:samples 500 :seed 42})  ;; wedge sampling
(approx/vertex-cover big)                          ;; 2-approx via maximal matching
(approx/k-center big 5 {:seed 42})                 ;; Gonzalez 2-approx metric k-center
```

For large directed graphs, `jaal.connectivity/reachability-counts-estimate` also provides O(V)-space HyperLogLog reachability estimates.

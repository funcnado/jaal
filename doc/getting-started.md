# Graph Basics, Models & Transforms

Jaal models graphs as immutable persistent data structures designed for `->` threading and interactive REPL exploration.

## Dual-Adjacency `Graph`

Every `jaal.model/Graph` keeps three persistent maps:

* `:nodes` — `{node-id node-data}`
* `:out-edges` — `{u {v weight}}`
* `:in-edges` — `{v {u weight}}`

Because both directions are indexed, `in-degree`, `predecessors`, and `transpose` run in **O(1)** time.

```clojure
(require '[jaal.core :as jaal])

(def g
  (-> (jaal/directed)
      (jaal/add-node :api {:role :gateway})
      (jaal/add-node :auth {:role :service})
      (jaal/add-node :db {:role :store})
      (jaal/add-edges [[:api :auth 12]
                       [:auth :db 4]
                       [:api :db 25]])))

(jaal/order g)           ;; => 3
(jaal/edge-count g)      ;; => 3
(jaal/successors g :api) ;; => {:auth 12, :db 25}
(jaal/predecessor-ids g :db) ;; => (:auth :api)

;; O(1) edge reversal
(jaal/successors (jaal/transpose g) :db)
;; => {:auth 4, :api 25}
```

Use `(jaal/undirected)` for undirected graphs — adding an edge `[u v w]` automatically mirrors both directions while `edge-count` counts undirected edges once.

## Transformations & Binary Operations

`jaal.transform` provides pure graph transformations and set-like operations:

```clojure
(require '[jaal.transform :as tx])

;; Subgraph & edge filtering
(tx/subgraph g #{:api :auth})
(tx/filter-edges g (fn [_u _v w] (< w 20)))

;; Edge weight mapping
(tx/map-edges g (fn [w] (* 2 w)))

;; Contract :auth into :api, keeping minimum parallel edge weight
(tx/contract g :api :auth min)

;; Graph isomorphism (VF2)
(tx/isomorphic? g (tx/relabel-nodes g {:api 1 :auth 2 :db 3}))
;; => true
```

Other operations in `jaal.transform` include `ego-graph`, `quotient-graph`, `line-graph`, `complement`, `power`, `union`, `intersection`, `difference`, `symmetric-difference`, `cartesian-product`, and `tensor-product`.

## Enforced `DAG`

When acyclicity is a domain invariant (build pipelines, task schedulers, dependency graphs), use `jaal.dag`:

```clojure
(require '[jaal.dag :as dag])

(def pipeline
  (-> (dag/new-dag)
      (dag/add-edges! [[:parse :typecheck 3]
                       [:typecheck :codegen 5]
                       [:parse :lint 2]
                       [:lint :package 4]
                       [:codegen :package 1]])))

;; Attempting to introduce a cycle returns nil (or throws with add-edge!)
(dag/add-edge pipeline :package :parse 1) ;; => nil

(dag/topological-generations pipeline)
;; => [[:parse] [:typecheck :lint] [:codegen] [:package]]

(dag/longest-path pipeline)
;; => {:nodes [:parse :typecheck :codegen :package], :weight 9}
```

## Parallel-Edge `MultiGraph`

When two nodes can share multiple distinct edges (flight routes, transit lines, multi-relation knowledge graphs), use `jaal.multi`:

```clojure
(require '[jaal.multi :as multi])

(def flights
  (-> (multi/directed)
      (multi/add-edges [[:nyc :lon {:airline :ba :price 520}]
                        [:nyc :lon {:airline :vs :price 480}]])))

(multi/edge-count flights :nyc :lon) ;; => 2
(multi/to-graph flights (fn [a b] (if (< (:price a) (:price b)) a b)))
```

## API Conventions

Jaal follows consistent conventions across all namespaces so results compose cleanly:

* **Graph-first threading** — every graph operation takes `g` as its first argument for `->` pipelines.
* **Standard return shapes**:
  * Weighted paths: `{:nodes [v0 ... vk], :weight total}` (or `nil` when unreachable).
  * Unweighted paths (`jaal.traversal/find-path`): `[v0 ... vk]` (or `nil` when unreachable).
  * Community partitions: `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`.
  * Spanning trees (`jaal.mst`): `{:edges [{:from u :to v :weight w} ...], :total-weight sum, :algorithm kw}`.
  * Max-flow (`jaal.flow`): `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm kw}`.
* **`nil` vs `ex-info`** — expected domain outcomes ("no path", "not bipartite", "would create a cycle in `dag/add-edge`") return `nil`; invalid arguments or wrong graph kind (e.g., passing a directed graph to `mst/kruskal`) throw `ex-info`. Bang variants (`dag/add-edge!`, `dag/from-graph!`) throw on failure.
* **Deterministic randomness** — every randomized routine (generators, mazes, Louvain/Leiden, Karger-Stein, Wilson's UST, approximation algorithms) accepts `{:seed <int>}` backed by a portable Mulberry32 PRNG, producing identical outputs across JVM Clojure, ClojureScript, and Babashka.
* **Self-loops & undirected degrees** — undirected edges are stored symmetrically and counted once by `edge-count`; degree counts follow graph-theory convention (each undirected self-loop contributes 2).

(ns jaal.flow
  "Unified entry point for Maximum Flow, Minimum Cut, and Minimum-Cost Flow
   algorithms."
  (:require [jaal.flow.impl.max-flow :as max-flow-ns]
            [jaal.flow.min-cost :as min-cost]
            [jaal.flow.min-cut :as min-cut]))

;; Maximum Flow
(def ^{:arglists '([g source sink] [g source sink opts])} max-flow
  "Computes maximum flow from `source` to `sink` in `g`.

   `opts` (optional map):
   - `:algorithm` — `:dinic` (default), `:edmonds-karp`, or `:push-relabel`
   - `:zero`, `:add`, `:subtract`, `:compare` — custom weight algebra"
  max-flow-ns/max-flow)

(def ^{:arglists '([g source sink] [g source sink opts])} edmonds-karp
  "Computes maximum flow from `source` to `sink` using Edmonds-Karp (BFS
   shortest augmenting paths).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm :edmonds-karp}`.

   Time complexity: O(V * E^2). Space complexity: O(V + E)."
  max-flow-ns/edmonds-karp)

(def ^{:arglists '([g source sink] [g source sink opts])} dinic
  "Computes maximum flow from `source` to `sink` using Dinic's algorithm
   (BFS level graphs + DFS blocking flow with current-arc optimization).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm :dinic}`.

   Time complexity: O(V^2 * E). Space complexity: O(V + E)."
  max-flow-ns/dinic)

(def ^{:arglists '([g source sink] [g source sink opts])} push-relabel
  "Computes maximum flow from `source` to `sink` using FIFO Push-Relabel
   (preflow-push).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm :push-relabel}`."
  max-flow-ns/push-relabel)

(def ^{:arglists '([{:keys [max-flow residual-graph source]}])} extract-min-cut
  "Extracts the s-t minimum cut partition from a `max-flow` result map.
   Returns `{:cut-value max-flow, :source-side #{...}, :sink-side #{...}}`."
  max-flow-ns/extract-min-cut)

;; Minimum Cut
(def ^{:arglists '([g source sink] [g source sink opts])} s-t-min-cut
  "Computes the minimum s-t cut separating `source` from `sink` in `g`.
   Accepts the same `opts` as `jaal.flow.impl.max-flow/max-flow`.
   Returns `{:cut-value val, :source-side #{...}, :sink-side #{...}}`."
  min-cut/s-t-min-cut)

(def ^{:arglists '([g])} stoer-wagner
  "Computes the deterministic global minimum cut of undirected weighted graph `g`
   using the Stoer-Wagner algorithm.

   Returns `{:cut-value val, :source-side #{...}, :sink-side #{...}}`.
   For graphs with fewer than 2 nodes, returns `{:cut-value 0, :source-side #{...}, :sink-side #{}}`.
   Throws if `g` is directed."
  min-cut/stoer-wagner)

(def ^{:arglists '([g] [g opts])} karger-stein
  "Estimates the global minimum cut of undirected weighted graph `g` using the
   randomized Karger-Stein recursive contraction algorithm.

   `opts` (optional map):
   - `:trials` — number of independent runs (default `(max 2 (long (math/ceil (math/log (max 2 n)))))`)
   - `:seed`   — optional integer seed for deterministic sampling

   Returns `{:cut-value val, :source-side #{...}, :sink-side #{...}}`.
   Throws if `g` is directed."
  min-cut/karger-stein)

(def ^{:arglists '([g])} gomory-hu-tree
  "Constructs a Gomory-Hu cut tree of undirected weighted graph `g` using
   Gusfield's algorithm (V - 1 s-t max-flow calls).

   The returned undirected `Graph` is a tree on the same vertices such that for
   every pair `(u, v)`, the minimum edge weight on the unique path between `u`
   and `v` equals the exact `u-v` minimum cut value in `g`.

   Throws if `g` is directed."
  min-cut/gomory-hu-tree)

(def ^{:arglists '([tree u v])} min-cut-query
  "Queries the minimum cut value between `u` and `v` from a `gomory-hu-tree`
   by taking the minimum edge weight along the unique tree path.
   Returns `nil` if `u == v` or either node is not present in `tree`."
  min-cut/min-cut-query)

;; Minimum-Cost Flow
(def ^{:arglists '([g] [g demand-fn capacity-fn cost-fn])} successive-shortest-path
  "Solves the Minimum-Cost Flow problem on directed graph `g` using Successive
   Shortest Path with Johnson vertex potentials and Dijkstra.

   - 1-arity: reads node demands (`number` or `:demand` key) and edge
     `{:capacity c :cost k}` maps.
   - 4-arity: uses `(demand-fn node-data)`, `(capacity-fn edge-data)`, and
     `(cost-fn edge-data)`.

   Demand convention: negative = supply, positive = demand.
   Returns `{:cost total-cost, :flows {[u v] flow ...}}`, `nil` if unbalanced
   or infeasible, or `:negative-cycle` if a negative-cost cycle exists."
  min-cost/successive-shortest-path)

(def ^{:arglists '([g] [g demand-fn capacity-fn cost-fn])} network-simplex
  "Solves the Minimum-Cost Flow problem on directed graph `g` using Primal
   Spanning-Tree Network Simplex with Bland's anti-cycling pricing rule.

   - 1-arity: reads node demands (`number` or `:demand` key) and edge
     `{:capacity c :cost k}` maps.
   - 4-arity: uses `(demand-fn node-data)`, `(capacity-fn edge-data)`, and
     `(cost-fn edge-data)`.

   Demand convention: negative = supply, positive = demand.
   Returns `{:cost total-cost, :flows {[u v] flow ...}}`, or `nil` if
   unbalanced or infeasible."
  min-cost/network-simplex)

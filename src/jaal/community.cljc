(ns jaal.community
  "Unified entry point for Community Detection algorithms, quality metrics,
   and partition utilities."
  (:require [jaal.community.impl.clique-percolation :as cpm]
            [jaal.community.fluid :as fluid]
            [jaal.community.impl.girvan-newman :as gn]
            [jaal.community.impl.infomap :as infomap]
            [jaal.community.impl.label-propagation :as lpa]
            [jaal.community.impl.leiden :as leiden]
            [jaal.community.local :as local]
            [jaal.community.impl.louvain :as louvain]
            [jaal.community.metrics :as metrics]
            [jaal.community.impl.walktrap :as walktrap]))

;; =============================================================================
;; Partition Inspection & Manipulation Helpers
;; =============================================================================

(defn for-node
  "Returns the community ID assigned to `node` in `partition`, or `nil`."
  [partition node]
  (get-in partition [:assignments node]))

(defn nodes-in
  "Returns the set of nodes belonging to community `comm-id` (or `#{}`)."
  [partition comm-id]
  (get-in partition [:communities comm-id] #{}))

(defn sizes
  "Returns `{comm-id node-count}` for all communities in `partition`."
  [partition]
  (reduce-kv (fn [m cid ns] (assoc m cid (count ns))) {} (:communities partition)))

(defn largest
  "Returns the node set `#{...}` of the largest community in `partition`, or `nil`."
  [partition]
  (when (seq (:communities partition))
    (reduce (fn [best ns] (if (> (count ns) (count best)) ns best))
            #{}
            (vals (:communities partition)))))

(defn merge-communities
  "Merges communities `cid-a` and `cid-b` in `partition`, returning a freshly
   normalized partition."
  [partition cid-a cid-b]
  (let [asgn' (reduce-kv (fn [m u c]
                           (assoc m u (if (= c cid-b) cid-a c)))
                         {}
                         (:assignments partition))]
    (metrics/normalize-partition asgn')))

;; =============================================================================
;; Metrics Re-exports
;; =============================================================================

(def ^{:arglists '([assignments])} normalize-partition
  "Normalizes `{node raw-comm-id}` into canonical result map:
   `{:assignments {node 0..k-1}, :communities {cid #{nodes}}, :num-communities k}`."
  metrics/normalize-partition)

(def ^{:arglists '([g partition] [g partition opts])} modularity
  "Computes Newman-Girvan modularity `Q` of `partition` (either a result map
   with `:assignments` or a `{node comm-id}` map) on `g`.

   `opts` (optional map):
   - `:resolution` — resolution parameter `gamma` (default `1.0`)
   - `:weight-fn`  — extracts numeric weight from edge data (default `(fn [w] (if (number? w) (double w) 1.0))`)

   Returns `0.0` for empty or edgeless graphs."
  metrics/modularity)

(def ^{:arglists '([p1 p2])} nmi
  "Computes Normalized Mutual Information (NMI) in `[0.0, 1.0]` between two
   partitions `p1` and `p2` (either result maps or `{node comm-id}` maps).
   `1.0` indicates identical partitions (up to label permutation)."
  metrics/nmi)

(def ^{:arglists '([g])} density
  "Computes the edge density of `g` in `[0.0, 1.0]` (loopless simple edges
   divided by maximum possible edges; `0.0` when `order <= 1`)."
  metrics/density)

(def ^{:arglists '([g node-set])} community-density
  "Computes the internal edge density of a subset of nodes `node-set` inside `g`."
  metrics/community-density)

(def ^{:arglists '([g partition])} average-community-density
  "Computes the average internal density across all communities in `partition`."
  metrics/average-community-density)

(def ^{:arglists '([g])} triangles-per-node
  "Returns `{node triangle-count}` for every vertex in `g` (treating edges as
   simple undirected adjacency)."
  metrics/triangles-per-node)

(def ^{:arglists '([g])} count-triangles
  "Returns the total number of distinct triangles in `g`."
  metrics/count-triangles)

(def ^{:arglists '([g node])} clustering-coefficient
  "Computes the local clustering coefficient of `node` in `g` (`0.0` if absent
   or degree `< 2`)."
  metrics/clustering-coefficient)

(def ^{:arglists '([g])} average-clustering-coefficient
  "Computes the mean local clustering coefficient across all nodes in `g`."
  metrics/average-clustering-coefficient)

(def ^{:arglists '([g])} transitivity
  "Computes the exact global clustering coefficient (transitivity) of `g`:
   `3 * triangles / wedges` (`0.0` if no wedges exist)."
  metrics/transitivity)

;; =============================================================================
;; Community Detection Algorithm Re-exports
;; =============================================================================

(def ^{:arglists '([g] [g opts])} label-propagation
  "Detects communities using asynchronous randomized Label Propagation.

   `opts` (optional map):
   - `:max-iterations` — default `100`
   - `:seed`           — optional integer seed for reproducible node ordering
   - `:weight-fn`      — numeric edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`.
   Time complexity: O(k * E)."
  lpa/detect)

(def ^{:arglists '([g] [g opts])} louvain
  "Detects communities using the Louvain modularity-optimization algorithm.

   `opts` (optional map):
   - `:resolution`     — resolution parameter `gamma` (default `1.0`)
   - `:min-gain`       — minimum modularity gain to accept a move (default `1e-7`)
   - `:max-iterations` — per-phase local move limit (default `100`)
   - `:seed`           — optional integer seed for deterministic execution
   - `:weight-fn`      — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  louvain/detect)

(def ^{:arglists '([g] [g opts])} louvain-hierarchical
  "Runs full hierarchical Louvain community detection, returning
   `{:levels [level-0-result ... final-result]}`."
  louvain/detect-hierarchical)

(def ^{:arglists '([g] [g opts])} leiden
  "Detects communities using the Leiden algorithm (guaranteed connected
   communities).

   `opts` (optional map):
   - `:resolution` — resolution parameter `gamma` (default `1.0`)
   - `:min-gain`   — minimum modularity gain (default `1e-7`)
   - `:max-levels` — maximum aggregation hierarchy depth (default `50`)
   - `:seed`       — optional integer seed for reproducible execution
   - `:weight-fn`  — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  leiden/detect)

(def ^{:arglists '([g] [g opts])} leiden-hierarchical
  "Runs full hierarchical Leiden community detection, returning
   `{:levels [level-0-result ... final-result]}` where every community at every
   level is guaranteed internally connected."
  leiden/detect-hierarchical)

(def ^{:arglists '([g] [g opts])} walktrap
  "Detects communities using the Walktrap algorithm.

   `opts` (optional map):
   - `:walk-length`        — random walk steps `t` (default `4`)
   - `:target-communities` — optional target community count (if omitted, picks
                             the dendrogram level maximizing modularity)
   - `:weight-fn`          — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  walktrap/detect)

(def ^{:arglists '([g] [g opts])} walktrap-hierarchical
  "Runs full hierarchical Walktrap clustering, returning
   `{:levels [level-0 ... final-level]}` ordered from finest (singleton) to
   coarsest partition.

   `opts` (optional map):
   - `:walk-length` — random walk steps `t` (default `4`)
   - `:weight-fn`   — numeric edge weight extractor"
  walktrap/detect-hierarchical)

(def ^{:arglists '([g] [g opts])} infomap
  "Detects communities by minimizing the two-level Map Equation `L(M)` over
   PageRank random-walk flow.

   `opts` (optional map):
   - `:teleport-prob`  — PageRank teleportation probability `tau` (default `0.15`)
   - `:max-iterations` — optimization pass limit (default `100`)
   - `:tolerance`      — minimum code-length improvement (default `1e-6`)
   - `:seed`           — optional integer seed for deterministic node order
   - `:weight-fn`      — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}},
            :num-communities k, :code-length L}`."
  infomap/detect)

(def ^{:arglists '([g] [g opts])} girvan-newman
  "Detects communities using the Girvan-Newman algorithm.

   `opts` (optional map):
   - `:target-communities` — optional desired number of communities; when omitted,
                             selects the dendrogram level maximizing modularity
                             on the original graph `g`

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  gn/detect)

(def ^{:arglists '([g] [g opts])} girvan-newman-hierarchical
  "Runs divisive Girvan-Newman edge-betweenness removal, recording a partition
   snapshot each time the number of connected components increases.

   `opts` (optional map):
   - `:target-communities` — optional early-stop community count

   Returns `{:levels [coarsest ... finest]}`."
  gn/detect-hierarchical)

(def ^{:arglists '([g] [g opts])} clique-percolation
  "Detects overlapping k-clique percolation communities in undirected graph `g`.

   `opts` (optional map):
   - `:k` — clique size >= 2 (default `3`, triangle percolation)

   Returns `{:memberships {node #{cid ...}}, :communities {cid #{node ...}},
            :num-communities count}`.
   Throws if `g` is directed or `k < 2`."
  cpm/detect-overlapping)

(def ^{:arglists '([{:keys [memberships]}])} overlapping->partition
  "Converts an overlapping CPM result into a disjoint partition map by assigning
   each covered node to its lowest community ID."
  cpm/to-partition)

(def ^{:arglists '([g] [g opts])} fluid-communities
  "Detects up to `k` communities using Asynchronous Fluid Communities.

   `opts` (optional map):
   - `:k` (or `:target-communities`) — target number of communities >= 1 (default `2`)
   - `:max-iterations`               — maximum propagation passes (default `100`)
   - `:seed`                         — optional integer seed for reproducible execution

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities m}`."
  fluid/detect)

(def ^{:arglists '([g seeds] [g seeds opts])} local-community
  "Detects the local community surrounding `seeds` (a collection of seed node
   IDs) by greedily adding frontier vertices (and pruning non-seed members) that
   maximize local fitness `f(S) = k_in / (k_in + k_out)^alpha`.

   `opts` (optional map):
   - `:alpha`          — resolution exponent > 0 (default `1.0`; larger = tighter)
   - `:max-iterations` — iteration cap (default `1000`)
   - `:weight-fn`      — numeric edge weight extractor

   Returns a set `#{node ...}` of node IDs in the detected local community."
  local/detect)

(ns jaal.property
  "Unified entry point for graph structural properties, invariants, coloring,
   planarity, tree decompositions, cliques, Eulerian trails, and
   Weisfeiler-Lehman hashing."
  (:refer-clojure :exclude [partition])
  (:require [jaal.property.bipartite :as bipartite]
            [jaal.property.clique :as clique]
            [jaal.property.coloring :as coloring]
            [jaal.property.cyclicity :as cyclicity]
            [jaal.property.eulerian :as eulerian]
            [jaal.property.planarity :as planarity]
            [jaal.property.structure :as structure]
            [jaal.property.impl.tree-decomposition :as td]
            [jaal.property.wl :as wl]))

;; Structure & Connectivity
(def ^{:arglists '([g])} tree?
  "Returns `true` if `g` is an undirected tree (non-empty, connected, acyclic)."
  structure/tree?)

(def ^{:arglists '([g])} forest?
  "Returns `true` if `g` is an undirected forest (loopless and acyclic).
   An empty undirected graph is a forest."
  structure/forest?)

(def ^{:arglists '([g])} arborescence?
  "Returns `true` if `g` is a directed arborescence (a rooted directed tree
   where every node is reachable from a unique root with in-degree 0)."
  structure/arborescence?)

(def ^{:arglists '([g])} arborescence-root
  "Returns the unique root node of directed arborescence `g`, or `nil` if `g`
   is not an arborescence."
  structure/arborescence-root)

(def ^{:arglists '([g])} branching?
  "Returns `true` if `g` is a directed forest (every vertex has in-degree <= 1
   and `g` is acyclic)."
  structure/branching?)

(def ^{:arglists '([g])} complete?
  "Returns `true` if `g` is a simple complete graph (every pair of distinct
   vertices is connected, with no self-loops)."
  structure/complete?)

(def ^{:arglists '([g k])} regular?
  "Returns `true` if `g` is `k`-regular:
   - Undirected: every vertex has degree `k` (self-loops count as 2).
   - Directed: every vertex has `in-degree == k` and `out-degree == k`."
  structure/regular?)

(def ^{:arglists '([g])} minimum-degree
  "Returns the minimum vertex degree in `g` (0 for an empty graph).
   For directed graphs, uses total degree `in-degree + out-degree`."
  structure/minimum-degree)

(def ^{:arglists '([g])} connected?
  "Returns `true` if `g` is connected (undirected) or strongly connected
   (directed). Empty graphs return `true`."
  structure/connected?)

(def ^{:arglists '([g])} strongly-connected?
  "Returns `true` if `g` is strongly connected (for undirected graphs, equivalent
   to `connected?`; empty graphs return `true`)."
  structure/strongly-connected?)

(def ^{:arglists '([g])} weakly-connected?
  "Returns `true` if `g` is weakly connected (empty graphs return `true`)."
  structure/weakly-connected?)

(def ^{:arglists '([g])} chordal?
  "Returns `true` if `g` is an undirected chordal (triangulated) graph — every
   cycle of length >= 4 has a chord.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  structure/chordal?)

(def ^{:arglists '([g])} perfect-elimination-ordering
  "Returns a Perfect Elimination Ordering (PEO) vector for undirected chordal
   graph `g` (each vertex's later neighbors in the returned order form a clique),
   or `nil` if `g` is directed or not chordal.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  structure/perfect-elimination-ordering)

(def ^{:arglists '([g])} chordal-max-clique
  "Finds an exact maximum clique of undirected chordal graph `g` in linear time
   via its PEO, or returns `nil` if `g` is directed or not chordal.

   Time complexity: O(V + E)."
  structure/chordal-max-clique)

(def ^{:arglists '([g])} chordal-max-independent-set
  "Finds an exact maximum independent set of undirected chordal graph `g` in
   linear time via its PEO, or returns `nil` if `g` is directed or not chordal.

   Time complexity: O(V + E)."
  structure/chordal-max-independent-set)

;; Cyclicity
(def ^{:arglists '([g])} acyclic?
  "Returns `true` if `g` contains no cycles (logical complement of `cyclic?`).

   Time complexity: O(V + E). Space complexity: O(V)."
  cyclicity/acyclic?)

(def ^{:arglists '([g])} cyclic?
  "Returns `true` if `g` contains at least one cycle (including self-loops).

   Time complexity: O(V + E). Space complexity: O(V)."
  cyclicity/cyclic?)

(def ^{:arglists '([g] [g opts])} simple-cycles
  "Enumerates all elementary (simple) directed cycles in `g` using Johnson's
   algorithm, returning vectors `[v0 v1 ... vk]` of distinct vertices in cycle
   order. Supports `:max-cycles` cap in `opts`.

   Time complexity: O((V + E)(C + 1))."
  cyclicity/simple-cycles)

(def ^{:arglists '([g])} cycle-basis
  "Computes a fundamental cycle basis of undirected graph `g` using a BFS
   spanning forest, returning a vector of simple cycles `[v0 v1 ... vk]`.
   For a loopless undirected graph, contains exactly `E - V + C` cycles."
  cyclicity/cycle-basis)

(def ^{:arglists '([g])} girth
  "Computes the girth of `g` — the edge-length of the shortest cycle in `g`
   (1 for self-loops), or `nil` if `g` is acyclic. Supports both undirected and
   directed graphs."
  cyclicity/girth)

;; Bipartite
(def ^{:arglists '([g])} bipartite?
  "Returns `true` if `g` is bipartite (2-colorable, no odd cycles or self-loops).

   Time complexity: O(V + E). Space complexity: O(V)."
  bipartite/bipartite?)

(def ^{:arglists '([g])} partition
  "Partitions a bipartite graph `g` into `{:left #{...} :right #{...}}`, or
   returns `nil` if `g` is not bipartite.

   Time complexity: O(V + E). Space complexity: O(V)."
  bipartite/partition)

(def ^{:arglists '([g])} two-coloring
  "Computes a 2-coloring `{node 0|1}` of `g` via BFS, or returns `nil` if `g`
   is not bipartite (contains an odd cycle or self-loop).

   Time complexity: O(V + E). Space complexity: O(V)."
  bipartite/coloring)

;; Eulerian
(def ^{:arglists '([g])} has-eulerian-circuit?
  "Returns `true` if `g` contains an Eulerian circuit (a closed walk using every
   edge exactly once). Returns `false` for an empty graph.

   - Undirected: all vertices have even degree and non-isolated vertices are connected.
   - Directed: `in-degree == out-degree` for all vertices and non-isolated vertices
     are in a single weakly connected component (hence strongly connected).

   Time complexity: O(V + E)."
  eulerian/has-eulerian-circuit?)

(def ^{:arglists '([g])} has-eulerian-path?
  "Returns `true` if `g` contains an Eulerian path (a walk using every edge
   exactly once). Returns `false` for an empty graph.

   - Undirected: 0 or 2 vertices of odd degree, non-isolated vertices connected.
   - Directed: either all balanced, or exactly one vertex with `out - in = 1`
     and one with `in - out = 1`, all others balanced, and non-isolated connected.

   Time complexity: O(V + E)."
  eulerian/has-eulerian-path?)

(def ^{:arglists '([g])} eulerian-circuit
  "Finds an Eulerian circuit in `g` using iterative Hierholzer's algorithm.
   Returns a vector of node IDs `[v0 v1 ... v0]`, or `nil` if no circuit exists.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  eulerian/eulerian-circuit)

(def ^{:arglists '([g])} eulerian-path
  "Finds an Eulerian path in `g` using iterative Hierholzer's algorithm.
   Returns a vector of node IDs `[v0 v1 ... vk]`, or `nil` if no path exists.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  eulerian/eulerian-path)

;; Cliques
(def ^{:arglists '([g])} all-maximal-cliques
  "Finds all maximal cliques in undirected graph `g` using Bron-Kerbosch with
   Tomita pivoting. Returns a vector of vertex sets `#{...}`.

   Throws if `g` is directed.
   Time complexity: O(3^(V/3)) worst case."
  clique/all-maximal-cliques)

(def ^{:arglists '([g])} max-clique
  "Finds a maximum-cardinality clique in undirected graph `g`.
   Returns a vertex set `#{...}` (empty set for an empty graph).

   Throws if `g` is directed.
   Time complexity: O(3^(V/3)) worst case."
  clique/max-clique)

(def ^{:arglists '([g k])} k-cliques
  "Finds all cliques of exact size `k` in undirected graph `g`.
   Returns a vector of vertex sets `#{...}` (`[]` when `k <= 0`).

   Throws if `g` is directed."
  clique/k-cliques)

;; Coloring
(def ^{:arglists '([g])} coloring-greedy
  "Computes a proper vertex coloring using Welsh-Powell (descending degree)
   greedy ordering.

   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   contains a self-loop.
   Time complexity: O(V^2)."
  coloring/coloring-greedy)

(def ^{:arglists '([g])} coloring-sdl
  "Computes a proper vertex coloring using Smallest-Degree-Last (SDL) ordering
   in O(V + E), guaranteeing at most `degeneracy(g) + 1` colors.
   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   contains a self-loop."
  coloring/coloring-sdl)

(def ^{:arglists '([g])} chordal-coloring
  "Computes an exact minimum vertex coloring of undirected chordal graph `g` in
   linear time via reverse PEO, or returns `nil` if `g` is directed, not chordal,
   or contains a self-loop."
  coloring/chordal-coloring)

(def ^{:arglists '([g])} coloring-dsatur
  "Computes a proper vertex coloring using the DSatur heuristic (at each step,
   colors the uncolored vertex with highest saturation degree, breaking ties by
   degree).

   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   contains a self-loop.
   Time complexity: O(V^2)."
  coloring/coloring-dsatur)

(def ^{:arglists '([g] [g opts])} coloring-exact
  "Computes an exact optimal vertex coloring (minimum chromatic number) via
   branch-and-bound backtracking seeded with DSatur's upper bound.

   `opts` (optional map):
   - `:timeout-ms` — time budget in milliseconds (default `5000`)

   Returns `{:chromatic-number k :colors {node color ...} :timed-out? bool}`,
   or `nil` if `g` contains a self-loop."
  coloring/coloring-exact)

(def ^{:arglists '([g colors])} valid-coloring?
  "Returns `true` if `colors` maps every node in `g` to a color such that no
   two adjacent nodes (including self-loops) share the same color."
  coloring/valid-coloring?)

;; Planarity
(def ^{:arglists '([g])} planar?
  "Returns `true` if `g` is an undirected planar graph (exact test via Brandes'
   linear-time Left-Right planarity algorithm). Returns `false` for directed
   graphs.

   Time complexity: O(V). Space complexity: O(V)."
  planarity/planar?)

(def ^{:arglists '([g])} planar-embedding
  "Computes an exact combinatorial planar embedding `{u [nbr1 nbr2 ...]}` for
   undirected graph `g` (mapping each vertex to its cyclic neighbor order), or
   returns `nil` if `g` is non-planar or directed.

   Self-loops are ignored for planarity. Every connected non-trivial component
   of the returned embedding satisfies Euler's formula `V - E + F = 2`.

   Time complexity: O(V). Space complexity: O(V)."
  planarity/planar-embedding)

(def ^{:arglists '([embedding])} embedding-faces
  "Traces all faces of a combinatorial planar embedding `{u [nbr1 nbr2 ...]}`
   returned by `planar-embedding`.

   Returns a vector of faces (each a vector of vertices in cyclic walk order).
   Isolated vertices (with empty neighbor lists) produce no half-edge faces."
  planarity/embedding-faces)

(def ^{:arglists '([g])} kuratowski-witness
  "Extracts a Kuratowski witness (an edge-minimal subdivision of K5 or K3,3)
   proving that undirected graph `g` is non-planar.

   Returns `nil` if `g` is planar or directed, otherwise:
   `{:type :k5|:k33, :nodes [...], :edges [[u v] ...], :subgraph <Graph>}`.

   Time complexity: O(E * V)."
  planarity/kuratowski-witness)

;; Tree Decomposition & Treewidth
(def ^{:arglists '([g] [g opts])} tree-decomposition
  "Constructs a valid tree decomposition of `g` via heuristic vertex elimination.

   `opts` (optional map):
   - `:heuristic` — `:min-degree` (default) or `:min-fill`

   Returns `{:bags {idx #{...}}, :tree <undirected Graph>, :width w}`.
   Time complexity: O(V^2) for `:min-degree`, O(V^3) for `:min-fill`."
  td/tree-decomposition)

(def ^{:arglists '([g] [g opts])} treewidth-upper-bound
  "Returns a heuristic upper bound on the treewidth of `g` using elimination
   ordering (`:heuristic` `:min-degree` or `:min-fill`)."
  td/treewidth-upper-bound)

(def ^{:arglists '([{:keys [bags tree width]} g])} valid-tree-decomposition?
  "Verifies that `td` (`{:bags ... :tree ... :width ...}`) is a valid tree
   decomposition of graph `g`:
   1. `:tree` is an undirected tree on the bag IDs (empty if `g` is empty)
   2. Vertex coverage: union of all bags equals the vertex set of `g`
   3. Edge coverage: every edge `(u, v)` of `g` is contained in some bag
   4. Running intersection: bags containing any vertex `v` induce a connected subtree
   5. Width equals `max(0, max(|bag|) - 1)`"
  td/valid?)

;; Weisfeiler-Lehman Hashing
(def ^{:arglists '([g] [g opts])} node-labels
  "Runs `iterations` rounds of 1-WL neighborhood color refinement on `g` and
   returns `{node label-hex-string}`.

   `opts` (optional map):
   - `:iterations`    — non-negative integer (default `3`)
   - `:node-label-fn` — `(fn [g u] ...)` initial node label (defaults to degree signature)

   Time complexity: O(k * (V + E log V))."
  wl/node-labels)

(def ^{:arglists '([g] [g opts])} graph-hash
  "Computes a deterministic 32-character lowercase hex structural hash of `g`
   using Weisfeiler-Lehman color refinement.

   Isomorphic graphs (with identical node labels under `:node-label-fn`) always
   produce the exact same hash.

   `opts`: `:iterations` (default `3`), `:node-label-fn`."
  wl/graph-hash)

(def ^{:arglists '([g1 g2] [g1 g2 opts])} wl-isomorphic?
  "Checks whether `g1` and `g2` are indistinguishable under the 1-WL test
   (necessary condition for graph isomorphism; for exact isomorphism see
   `jaal.transform/isomorphic?`)."
  wl/wl-isomorphic?)

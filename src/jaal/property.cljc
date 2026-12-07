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
            [jaal.property.tree-decomposition :as td]
            [jaal.property.wl :as wl]))

;; Structure & Connectivity
(def tree? structure/tree?)
(def forest? structure/forest?)
(def arborescence? structure/arborescence?)
(def arborescence-root structure/arborescence-root)
(def branching? structure/branching?)
(def complete? structure/complete?)
(def regular? structure/regular?)
(def minimum-degree structure/minimum-degree)
(def connected? structure/connected?)
(def strongly-connected? structure/strongly-connected?)
(def weakly-connected? structure/weakly-connected?)
(def chordal? structure/chordal?)
(def perfect-elimination-ordering structure/perfect-elimination-ordering)

;; Cyclicity
(def acyclic? cyclicity/acyclic?)
(def cyclic? cyclicity/cyclic?)

;; Bipartite
(def bipartite? bipartite/bipartite?)
(def partition bipartite/partition)
(def two-coloring bipartite/coloring)

;; Eulerian
(def has-eulerian-circuit? eulerian/has-eulerian-circuit?)
(def has-eulerian-path? eulerian/has-eulerian-path?)
(def eulerian-circuit eulerian/eulerian-circuit)
(def eulerian-path eulerian/eulerian-path)

;; Cliques
(def all-maximal-cliques clique/all-maximal-cliques)
(def max-clique clique/max-clique)
(def k-cliques clique/k-cliques)

;; Coloring
(def coloring-greedy coloring/coloring-greedy)
(def coloring-dsatur coloring/coloring-dsatur)
(def coloring-exact coloring/coloring-exact)
(def valid-coloring? coloring/valid-coloring?)

;; Planarity
(def planar? planarity/planar?)
(def planar-embedding planarity/planar-embedding)
(def embedding-faces planarity/embedding-faces)
(def kuratowski-witness planarity/kuratowski-witness)

;; Tree Decomposition & Treewidth
(def tree-decomposition td/tree-decomposition)
(def treewidth-upper-bound td/treewidth-upper-bound)
(def valid-tree-decomposition? td/valid?)

;; Weisfeiler-Lehman Hashing
(def node-labels wl/node-labels)
(def graph-hash wl/graph-hash)
(def wl-isomorphic? wl/wl-isomorphic?)

(ns jaal.core
  "Public entry point for the Jaal graph library."
  (:require [jaal.model :as model]))

(def ^{:arglists '([kind])} new-graph
  "Creates an empty graph of `kind` (`:directed` or `:undirected`)."
  model/new-graph)

(def ^{:arglists '([])} directed
  "Creates an empty directed graph."
  model/directed)

(def ^{:arglists '([])} undirected
  "Creates an empty undirected graph."
  model/undirected)

(def ^{:arglists '([g])} directed?
  "Returns true if `g` is a directed graph."
  model/directed?)

(def ^{:arglists '([g])} undirected?
  "Returns true if `g` is an undirected graph."
  model/undirected?)

(def ^{:arglists '([g id] [g id data])} add-node
  "Adds node `id` with optional `data` (defaults to nil).
   Replaces existing data if the node already exists."
  model/add-node)

(def ^{:arglists '([g id])} remove-node
  "Removes node `id` and all incident edges from `g`."
  model/remove-node)

(def ^{:arglists '([g src dst] [g src dst weight])} add-edge
  "Adds an edge from `src` to `dst` with optional `weight` (defaults to 1).
   Ensures both endpoints exist in `:nodes` (defaulting to nil) without
   overwriting existing node data. For undirected graphs, adds both directions."
  model/add-edge)

(def ^{:arglists '([g src dst weight default-data])} add-edge-ensure
  "Adds an edge from `src` to `dst` with `weight`, creating any missing endpoint
   nodes with `default-data`. Preserves data for nodes that already exist."
  model/add-edge-ensure)

(def ^{:arglists '([g src dst weight node-fn])} add-edge-with
  "Adds an edge from `src` to `dst` with `weight`, creating any missing endpoint
   nodes by calling `(node-fn id)`. Preserves data for nodes that already exist."
  model/add-edge-with)

(def ^{:arglists '([g src dst weight combine-fn])} add-edge-with-combine
  "Adds an edge from `src` to `dst` with `weight`. If an edge already exists
   between `src` and `dst`, combines the existing and new weights using
   `(combine-fn existing-weight new-weight)`. Ensures missing endpoint nodes exist."
  model/add-edge-with-combine)

(def ^{:arglists '([g edges])} add-edges
  "Adds a sequence of edges to `g`. Each edge may be `[src dst]` (weight 1)
   or `[src dst weight]`."
  model/add-edges)

(def ^{:arglists '([g src dst])} remove-edge
  "Removes the edge from `src` to `dst`. For undirected graphs, removes both directions."
  model/remove-edge)

(def ^{:arglists '([g id])} has-node?
  "Returns true if node `id` is present in `g`."
  model/has-node?)

(def ^{:arglists '([g src dst])} has-edge?
  "Returns true if an edge from `src` to `dst` exists in `g`."
  model/has-edge?)

(def ^{:arglists '([g id] [g id not-found])} node-data
  "Returns the data associated with node `id`, or `not-found` (default nil)."
  model/node-data)

(def ^{:arglists '([g src dst] [g src dst not-found])} edge-data
  "Returns the weight/data associated with edge `src -> dst`, or `not-found` (default nil)."
  model/edge-data)

(def ^{:arglists '([g])} nodes
  "Returns a sequence of all node IDs in `g` (including isolated nodes)."
  model/nodes)

(def ^{:arglists '([g id])} out-edges
  "Returns a map of `{dst weight}` for outgoing edges from `id`."
  model/out-edges)

(def ^{:arglists '([g id])} in-edges
  "Returns a map of `{src weight}` for incoming edges into `id`."
  model/in-edges)

(def ^{:arglists '([g id])} successors
  "Returns a map of `{dst weight}` for outgoing neighbors of `id`."
  model/successors)

(def ^{:arglists '([g id])} predecessors
  "Returns a map of `{src weight}` for incoming neighbors of `id`."
  model/predecessors)

(def ^{:arglists '([g id])} neighbors
  "Returns a map of `{neighbor weight}` for all nodes connected to `id`.
   For undirected graphs, identical to `successors`.
   For directed graphs, returns the union of incoming and outgoing neighbors,
   with outgoing edge weights taking precedence on bidirectional pairs."
  model/neighbors)

(def ^{:arglists '([g id])} successor-ids
  "Returns a sequence of outgoing neighbor IDs for `id`."
  model/successor-ids)

(def ^{:arglists '([g id])} predecessor-ids
  "Returns a sequence of incoming neighbor IDs for `id`."
  model/predecessor-ids)

(def ^{:arglists '([g id])} neighbor-ids
  "Returns a sequence of all connected neighbor IDs for `id`."
  model/neighbor-ids)

(def ^{:arglists '([g id])} out-degree
  "Returns the number of outgoing edges from `id`."
  model/out-degree)

(def ^{:arglists '([g id])} in-degree
  "Returns the number of incoming edges into `id`."
  model/in-degree)

(def ^{:arglists '([g])} order
  "Returns the number of nodes (order) in `g`."
  model/order)

(def ^{:arglists '([g])} node-count
  "Returns the number of nodes in `g` (alias for `order`)."
  model/node-count)

(def ^{:arglists '([g])} edge-count
  "Returns the number of edges in `g`."
  model/edge-count)

(def ^{:arglists '([g])} transpose
  "Reverses all edge directions in O(1) time. No-op for undirected graphs."
  model/transpose)

(def ^{:arglists '([kind edges])} from-edges
  "Builds a graph of `kind` (`:directed` or `:undirected`) from a sequence
   of `[src dst]` or `[src dst weight]` tuples."
  model/from-edges)

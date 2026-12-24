(ns jaal.model
  "Core graph data structure and primitive operations.

   Uses a dual-adjacency representation (`out-edges` and `in-edges`) for
   O(1) edge lookups, O(1) transpose, and efficient bidirectional traversal.")

(defrecord Graph [kind nodes out-edges in-edges])

(defn graph?
  "Returns true if `x` is a persistent `jaal.model.Graph`."
  [x]
  (instance? Graph x))

(defn ensure-graph!
  "Validates that `g` is a `jaal.model.Graph`, throwing `ex-info` otherwise
   (e.g., when a `jaal.csr.CSRGraph`, `DAG`, or `MultiGraph` is passed to a
   `Graph`-only operation). Returns `g`."
  ([g]
   (ensure-graph! g nil))
  ([g fn-name]
   (if (instance? Graph g)
     g
     (throw (ex-info (str (when fn-name (str fn-name ": "))
                          "Expected a jaal.model.Graph, got " (pr-str (type g))
                          " (convert CSRGraph with jaal.csr/to-graph, DAG with jaal.dag/to-graph, or MultiGraph with jaal.multi/to-graph)")
                     {:value g :fn fn-name})))))

(defn new-graph
  "Creates an empty graph of `kind` (`:directed` or `:undirected`)."
  [kind]
  {:pre [(contains? #{:directed :undirected} kind)]}
  (->Graph kind {} {} {}))

(defn directed
  "Creates an empty directed graph."
  []
  (new-graph :directed))

(defn undirected
  "Creates an empty undirected graph."
  []
  (new-graph :undirected))

(defn directed?
  "Returns true if `g` is a directed graph."
  [g]
  (ensure-graph! g "directed?")
  (= :directed (:kind g)))

(defn undirected?
  "Returns true if `g` is an undirected graph."
  [g]
  (ensure-graph! g "undirected?")
  (= :undirected (:kind g)))

(defn add-node
  "Adds node `id` with optional `data` (defaults to nil).
   Replaces existing data if the node already exists."
  ([g id]
   (add-node g id nil))
  ([g id data]
   (ensure-graph! g "add-node")
   (assoc-in g [:nodes id] data)))

(defn- ensure-node
  [nodes id default-data]
  (if (contains? nodes id)
    nodes
    (assoc nodes id default-data)))

(defn- ensure-node-with
  [nodes id f]
  (if (contains? nodes id)
    nodes
    (assoc nodes id (f id))))

(defn- put-edge-raw
  [g nodes' src dst weight]
  (let [out' (assoc-in (:out-edges g) [src dst] weight)
        in'  (assoc-in (:in-edges g) [dst src] weight)]
    (if (undirected? g)
      (->Graph (:kind g)
               nodes'
               (assoc-in out' [dst src] weight)
               (assoc-in in' [src dst] weight))
      (->Graph (:kind g) nodes' out' in'))))

(defn- dissoc-nested
  [m k1 k2]
  (if-let [inner (get m k1)]
    (let [updated (dissoc inner k2)]
      (if (empty? updated)
        (dissoc m k1)
        (assoc m k1 updated)))
    m))

(defn add-edge
  "Adds an edge from `src` to `dst` with optional `weight` (defaults to 1).
   Ensures both endpoints exist in `:nodes` (defaulting to nil) without
   overwriting existing node data. For undirected graphs, adds both directions."
  ([g src dst]
   (add-edge g src dst 1))
  ([g src dst weight]
   (let [nodes' (-> (:nodes g)
                    (ensure-node src nil)
                    (ensure-node dst nil))]
     (put-edge-raw g nodes' src dst weight))))

(defn add-edge-ensure
  "Adds an edge from `src` to `dst` with `weight`, creating any missing endpoint
   nodes with `default-data`. Preserves data for nodes that already exist."
  [g src dst weight default-data]
  (let [nodes' (-> (:nodes g)
                   (ensure-node src default-data)
                   (ensure-node dst default-data))]
    (put-edge-raw g nodes' src dst weight)))

(defn add-edge-with
  "Adds an edge from `src` to `dst` with `weight`, creating any missing endpoint
   nodes by calling `(node-fn id)`. Preserves data for nodes that already exist."
  [g src dst weight node-fn]
  (let [nodes' (-> (:nodes g)
                   (ensure-node-with src node-fn)
                   (ensure-node-with dst node-fn))]
    (put-edge-raw g nodes' src dst weight)))

(defn add-edge-with-combine
  "Adds an edge from `src` to `dst` with `weight`. If an edge already exists
   between `src` and `dst`, combines the existing and new weights using
   `(combine-fn existing-weight new-weight)`. Ensures missing endpoint nodes exist."
  [g src dst weight combine-fn]
  (let [existing (get-in (:out-edges g) [src dst] ::not-found)
        weight'  (if (= ::not-found existing)
                   weight
                   (combine-fn existing weight))]
    (add-edge g src dst weight')))

(defn add-edges
  "Adds a sequence of edges to `g`. Each edge may be `[src dst]` (weight 1)
   or `[src dst weight]`."
  [g edges]
  (reduce (fn [acc edge]
            (let [[src dst weight] edge]
              (if (= 2 (count edge))
                (add-edge acc src dst)
                (add-edge acc src dst weight))))
          g
          edges))

(defn remove-edge
  "Removes the edge from `src` to `dst`. For undirected graphs, removes both directions."
  [g src dst]
  (let [out' (dissoc-nested (:out-edges g) src dst)
        in'  (dissoc-nested (:in-edges g) dst src)]
    (if (undirected? g)
      (->Graph (:kind g)
               (:nodes g)
               (dissoc-nested out' dst src)
               (dissoc-nested in' src dst))
      (->Graph (:kind g) (:nodes g) out' in'))))

(defn remove-node
  "Removes node `id` and all incident edges from `g`."
  [g id]
  (ensure-graph! g "remove-node")
  (let [out-nbrs (keys (get (:out-edges g) id))
        in-nbrs  (keys (get (:in-edges g) id))
        out'     (-> (reduce #(dissoc-nested %1 %2 id) (:out-edges g) in-nbrs)
                     (dissoc id))
        in'      (-> (reduce #(dissoc-nested %1 %2 id) (:in-edges g) out-nbrs)
                     (dissoc id))]
    (->Graph (:kind g)
             (dissoc (:nodes g) id)
             out'
             in')))

(defn has-node?
  "Returns true if node `id` is present in `g`."
  [g id]
  (ensure-graph! g "has-node?")
  (contains? (:nodes g) id))

(defn has-edge?
  "Returns true if an edge from `src` to `dst` exists in `g`."
  [g src dst]
  (ensure-graph! g "has-edge?")
  (contains? (get (:out-edges g) src) dst))

(defn node-data
  "Returns the data associated with node `id`, or `not-found` (default nil)."
  ([g id]
   (ensure-graph! g "node-data")
   (get (:nodes g) id))
  ([g id not-found]
   (ensure-graph! g "node-data")
   (get (:nodes g) id not-found)))

(defn edge-data
  "Returns the weight/data associated with edge `src -> dst`, or `not-found` (default nil)."
  ([g src dst]
   (ensure-graph! g "edge-data")
   (get-in (:out-edges g) [src dst]))
  ([g src dst not-found]
   (ensure-graph! g "edge-data")
   (get-in (:out-edges g) [src dst] not-found)))

(defn nodes
  "Returns a sequence of all node IDs in `g` (including isolated nodes)."
  [g]
  (ensure-graph! g "nodes")
  (or (keys (:nodes g)) ()))

(defn out-edges
  "Returns a map of `{dst weight}` for outgoing edges from `id`."
  [g id]
  (ensure-graph! g "out-edges")
  (get (:out-edges g) id {}))

(defn in-edges
  "Returns a map of `{src weight}` for incoming edges into `id`."
  [g id]
  (ensure-graph! g "in-edges")
  (get (:in-edges g) id {}))

(defn successors
  "Returns a map of `{dst weight}` for outgoing neighbors of `id`."
  [g id]
  (out-edges g id))

(defn predecessors
  "Returns a map of `{src weight}` for incoming neighbors of `id`."
  [g id]
  (in-edges g id))

(defn neighbors
  "Returns a map of `{neighbor weight}` for all nodes connected to `id`.
   For undirected graphs, identical to `successors`.
   For directed graphs, returns the union of incoming and outgoing neighbors,
   with outgoing edge weights taking precedence on bidirectional pairs."
  [g id]
  (if (undirected? g)
    (successors g id)
    (merge (predecessors g id) (successors g id))))

(defn successor-ids
  "Returns a sequence of outgoing neighbor IDs for `id`."
  [g id]
  (or (keys (successors g id)) ()))

(defn predecessor-ids
  "Returns a sequence of incoming neighbor IDs for `id`."
  [g id]
  (or (keys (predecessors g id)) ()))

(defn neighbor-ids
  "Returns a sequence of all connected neighbor IDs for `id`."
  [g id]
  (or (keys (neighbors g id)) ()))

(defn out-degree
  "Returns the number of outgoing edges from `id`."
  [g id]
  (ensure-graph! g "out-degree")
  (count (get (:out-edges g) id)))

(defn in-degree
  "Returns the number of incoming edges into `id`."
  [g id]
  (ensure-graph! g "in-degree")
  (count (get (:in-edges g) id)))

(defn order
  "Returns the number of nodes (order) in `g`."
  [g]
  (ensure-graph! g "order")
  (count (:nodes g)))

(defn node-count
  "Returns the number of nodes in `g` (alias for `order`)."
  [g]
  (order g))

(defn edge-count
  "Returns the number of edges in `g`."
  [g]
  (let [out   (:out-edges g)
        total (reduce + 0 (map count (vals out)))]
    (if (directed? g)
      total
      (let [self-loops (reduce-kv (fn [cnt u nbrs]
                                    (if (contains? nbrs u) (inc cnt) cnt))
                                  0
                                  out)]
        (+ self-loops (quot (- total self-loops) 2))))))

(defn transpose
  "Reverses all edge directions in O(1) time. No-op for undirected graphs."
  [g]
  (if (undirected? g)
    g
    (->Graph :directed (:nodes g) (:in-edges g) (:out-edges g))))

(defn from-edges
  "Builds a graph of `kind` (`:directed` or `:undirected`) from a sequence
   of `[src dst]` or `[src dst weight]` tuples."
  [kind edges]
  (add-edges (new-graph kind) edges))

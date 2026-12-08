(ns jaal.multi.model
  "Edge-ID indexed multigraph model supporting parallel edges and self-loops on
   both directed and undirected graphs, plus deterministic collapse to simple
   `jaal.model/Graph`."
  (:require [clojure.set :as set]
            [jaal.model :as model]))

(defrecord MultiGraph [kind nodes edges out-edge-ids in-edge-ids next-edge-id])

;; =============================================================================
;; Construction & Predicates
;; =============================================================================

(defn multigraph?
  "Returns `true` if `x` is a `MultiGraph`."
  [x]
  (instance? MultiGraph x))

(defn- ensure-multigraph!
  [x]
  (when-not (multigraph? x)
    (throw (ex-info (str "Expected a jaal.multi.model.MultiGraph, got: " (pr-str x))
                    {:value x}))))

(defn new-graph
  "Creates a new empty `MultiGraph` of `kind` (`:directed` or `:undirected`). O(1)."
  [kind]
  (when-not (contains? #{:directed :undirected} kind)
    (throw (ex-info (str "Invalid graph kind: " (pr-str kind)
                         ". Expected :directed or :undirected")
                    {:kind kind})))
  (->MultiGraph kind {} {} {} {} 0))

(defn directed
  "Creates a new empty directed `MultiGraph`. O(1)."
  []
  (new-graph :directed))

(defn undirected
  "Creates a new empty undirected `MultiGraph`. O(1)."
  []
  (new-graph :undirected))

(defn kind
  "Returns `:directed` or `:undirected`."
  [mg]
  (ensure-multigraph! mg)
  (:kind mg))

(defn directed?
  "Returns `true` if `mg` is a directed `MultiGraph`."
  [mg]
  (= :directed (kind mg)))

(defn undirected?
  "Returns `true` if `mg` is an undirected `MultiGraph`."
  [mg]
  (= :undirected (kind mg)))

;; =============================================================================
;; Node Operations
;; =============================================================================

(defn add-node
  "Adds node `id` (default data `nil`) to `mg`, updating data if already present. O(1)."
  ([mg id]
   (add-node mg id nil))
  ([mg id data]
   (ensure-multigraph! mg)
   (assoc-in mg [:nodes id] data)))

(defn has-node?
  "Returns `true` if `id` exists in `mg`. O(1)."
  [mg id]
  (ensure-multigraph! mg)
  (contains? (:nodes mg) id))

(defn node-data
  "Returns data associated with `id` (or `default` / `nil` if absent). O(1)."
  ([mg id]
   (ensure-multigraph! mg)
   (get (:nodes mg) id))
  ([mg id default]
   (ensure-multigraph! mg)
   (get (:nodes mg) id default)))

(defn nodes
  "Returns a sequence of all node IDs in `mg`."
  [mg]
  (ensure-multigraph! mg)
  (keys (:nodes mg)))

(defn order
  "Returns the number of nodes in `mg`. O(1)."
  [mg]
  (ensure-multigraph! mg)
  (count (:nodes mg)))

(def ^{:arglists '([mg])} node-count
  "Alias for `order`."
  order)

;; =============================================================================
;; Edge Operations (Edge-ID Indexed)
;; =============================================================================

(defn- disj-index
  [idx-map node eid]
  (if-let [s (get idx-map node)]
    (let [s' (disj s eid)]
      (if (empty? s')
        (dissoc idx-map node)
        (assoc idx-map node s')))
    idx-map))

(defn- remove-edge-raw
  [mg eid]
  (if-let [[u v _] (get (:edges mg) eid)]
    (let [edges' (dissoc (:edges mg) eid)
          out1   (disj-index (:out-edge-ids mg) u eid)
          in1    (disj-index (:in-edge-ids mg) v eid)
          [out2 in2] (if (= :undirected (:kind mg))
                       [(disj-index out1 v eid) (disj-index in1 u eid)]
                       [out1 in1])]
      (->MultiGraph (:kind mg) (:nodes mg) edges' out2 in2 (:next-edge-id mg)))
    mg))

(defn remove-edge
  "Removes the single edge with `edge-id` from `mg`. No-op if absent. O(1)."
  [mg edge-id]
  (ensure-multigraph! mg)
  (remove-edge-raw mg edge-id))

(defn remove-node
  "Removes node `id` and all incident edges from `mg`. O(deg(v))."
  [mg id]
  (ensure-multigraph! mg)
  (let [eids (set/union (get-in mg [:out-edge-ids id] #{})
                        (get-in mg [:in-edge-ids id] #{}))
        mg1  (reduce remove-edge-raw mg eids)]
    (->MultiGraph (:kind mg1)
                  (dissoc (:nodes mg1) id)
                  (:edges mg1)
                  (dissoc (:out-edge-ids mg1) id)
                  (dissoc (:in-edge-ids mg1) id)
                  (:next-edge-id mg1))))

(defn add-edge
  "Adds an edge from `from` to `to` (default data `1`), auto-ensuring missing
   endpoint nodes with `nil` data.

   Returns `[updated-mg edge-id]` where `edge-id` is a unique sequential integer
   starting at `0`. O(1)."
  ([mg from to]
   (add-edge mg from to 1))
  ([mg from to data]
   (ensure-multigraph! mg)
   (let [eid    (:next-edge-id mg)
         nodes1 (let [ns (:nodes mg)
                      n1 (if (contains? ns from) ns (assoc ns from nil))]
                  (if (contains? n1 to) n1 (assoc n1 to nil)))
         edges1 (assoc (:edges mg) eid [from to data])
         out1   (update (:out-edge-ids mg) from (fnil conj #{}) eid)
         in1    (update (:in-edge-ids mg) to (fnil conj #{}) eid)
         [out2 in2] (if (= :undirected (:kind mg))
                      [(update out1 to (fnil conj #{}) eid)
                       (update in1 from (fnil conj #{}) eid)]
                      [out1 in1])]
     [(->MultiGraph (:kind mg) nodes1 edges1 out2 in2 (inc eid))
      eid])))

(defn add-edges
  "Adds a sequence of `[from to]` or `[from to data]` tuples to `mg`, returning
   the updated `MultiGraph`."
  [mg edges]
  (ensure-multigraph! mg)
  (reduce (fn [acc e]
            (let [[u v d] e]
              (first (if (= 2 (count e))
                       (add-edge acc u v)
                       (add-edge acc u v d)))))
          mg
          edges))

(defn from-edges
  "Creates a `MultiGraph` of `kind` (`:directed` or `:undirected`) from a
   sequence of `[from to]` or `[from to data]` edges."
  [kind edges]
  (add-edges (new-graph kind) edges))

(defn has-edge?
  "Returns `true` if `edge-id` exists in `mg`. O(1)."
  [mg edge-id]
  (ensure-multigraph! mg)
  (contains? (:edges mg) edge-id))

(defn edge
  "Returns `{:id edge-id :from u :to v :data d}` for `edge-id`, or `nil`."
  [mg edge-id]
  (ensure-multigraph! mg)
  (when-let [[u v d] (get (:edges mg) edge-id)]
    {:id edge-id :from u :to v :data d}))

(defn edge-data
  "Returns the data payload of `edge-id`, or `nil` if absent. O(1)."
  [mg edge-id]
  (ensure-multigraph! mg)
  (when-let [[_ _ d] (get (:edges mg) edge-id)]
    d))

(defn edge-ids
  "Returns a sequence of all edge IDs in `mg`."
  [mg]
  (ensure-multigraph! mg)
  (keys (:edges mg)))

(defn all-edges
  "Returns a vector of `{:id eid :from u :to v :data d}` sorted by `:id`."
  [mg]
  (ensure-multigraph! mg)
  (mapv (fn [[eid [u v d]]] {:id eid :from u :to v :data d})
        (sort-by key (:edges mg))))

(defn edges-between
  "Returns a vector of `{:id eid :from u :to v :data d}` for all parallel edges
   from `from` to `to` (in either direction for undirected multigraphs), sorted
   by `:id`."
  [mg from to]
  (ensure-multigraph! mg)
  (let [undir? (= :undirected (:kind mg))
        edges  (:edges mg)]
    (->> (get-in mg [:out-edge-ids from])
         (keep (fn [eid]
                 (let [[u v d] (get edges eid)]
                   (when (or (and (= u from) (= v to))
                             (and undir? (= u to) (= v from)))
                     {:id eid :from u :to v :data d}))))
         (sort-by :id)
         vec)))

(defn has-edge-between?
  "Returns `true` if at least one edge connects `from` to `to`."
  [mg from to]
  (boolean (seq (edges-between mg from to))))

(defn edge-count
  "Returns edge count:
   - 1-arity `(edge-count mg)`: total number of physical edges in `mg` (O(1))
   - 3-arity `(edge-count mg from to)`: number of parallel edges between `from` and `to`"
  ([mg]
   (ensure-multigraph! mg)
   (count (:edges mg)))
  ([mg from to]
   (count (edges-between mg from to))))

(defn successors
  "Returns a vector of `{:node dst :edge-id eid :data d}` for all outgoing edges
   from `id` (or incident edges for undirected multigraphs), sorted by `:edge-id`."
  [mg id]
  (ensure-multigraph! mg)
  (let [undir? (= :undirected (:kind mg))
        edges  (:edges mg)]
    (->> (get-in mg [:out-edge-ids id])
         (keep (fn [eid]
                 (let [[u v d] (get edges eid)]
                   (cond
                     (= u id)             {:node v :edge-id eid :data d}
                     (and undir? (= v id)) {:node u :edge-id eid :data d}))))
         (sort-by :edge-id)
         vec)))

(defn predecessors
  "Returns a vector of `{:node src :edge-id eid :data d}` for all incoming edges
   to `id` (or incident edges for undirected multigraphs), sorted by `:edge-id`."
  [mg id]
  (ensure-multigraph! mg)
  (let [undir? (= :undirected (:kind mg))
        edges  (:edges mg)]
    (->> (get-in mg [:in-edge-ids id])
         (keep (fn [eid]
                 (let [[u v d] (get edges eid)]
                   (cond
                     (= v id)             {:node u :edge-id eid :data d}
                     (and undir? (= u id)) {:node v :edge-id eid :data d}))))
         (sort-by :edge-id)
         vec)))

(defn- count-self-loops
  [mg id]
  (let [edges (:edges mg)]
    (reduce (fn [c eid]
              (let [[u v _] (get edges eid)]
                (if (and (= u id) (= v id)) (inc c) c)))
            0
            (get-in mg [:out-edge-ids id]))))

(defn out-degree
  "Returns the out-degree of `id`. For undirected multigraphs, each self-loop
   contributes `2` to degree."
  [mg id]
  (ensure-multigraph! mg)
  (let [base (count (get-in mg [:out-edge-ids id]))]
    (if (= :undirected (:kind mg))
      (+ base (count-self-loops mg id))
      base)))

(defn in-degree
  "Returns the in-degree of `id`. For undirected multigraphs, each self-loop
   contributes `2` to degree."
  [mg id]
  (ensure-multigraph! mg)
  (let [base (count (get-in mg [:in-edge-ids id]))]
    (if (= :undirected (:kind mg))
      (+ base (count-self-loops mg id))
      base)))

(defn degree
  "Returns total degree of `id` (`in-degree + out-degree` for directed;
   `out-degree` with self-loops counting as 2 for undirected)."
  [mg id]
  (ensure-multigraph! mg)
  (if (= :undirected (:kind mg))
    (out-degree mg id)
    (+ (in-degree mg id) (out-degree mg id))))

;; =============================================================================
;; Collapse to Simple Graph
;; =============================================================================

(defn to-graph
  "Collapses `mg` into a simple `jaal.model/Graph` of the same kind.

   - 1-arity `(to-graph mg)`: deterministic collapse keeping the earliest edge
     (lowest `edge-id`) between each pair of nodes.
   - 2-arity `(to-graph mg combine-fn)`: folds parallel edges in ascending
     `edge-id` order using `(combine-fn existing-data new-data)`."
  ([mg]
   (to-graph mg (fn [existing _new] existing)))
  ([mg combine-fn]
   (ensure-multigraph! mg)
   (let [base (reduce-kv model/add-node (model/new-graph (:kind mg)) (:nodes mg))]
     (reduce (fn [g [_ [u v d]]]
               (model/add-edge-with-combine g u v d combine-fn))
             base
             (sort-by key (:edges mg))))))

(defn to-graph-min
  "Collapses parallel edges in `mg` keeping the minimum weight (`min`)."
  [mg]
  (to-graph mg min))

(defn to-graph-max
  "Collapses parallel edges in `mg` keeping the maximum weight (`max`)."
  [mg]
  (to-graph mg max))

(defn to-graph-sum
  "Collapses parallel edges in `mg` summing weights (`+` or custom `add-fn`)."
  ([mg]
   (to-graph mg +))
  ([mg add-fn]
   (to-graph mg add-fn)))

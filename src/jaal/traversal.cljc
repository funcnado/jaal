(ns jaal.traversal
  "Graph traversal algorithms — BFS, DFS, Best-First, Random discovery,
   stateful `fold-walk`, unweighted path finding, random walks, and
   topological sorting."
  (:require [jaal.internal.rng :as rng]
            [jaal.model :as model]
            [jaal.traversal.implicit :as implicit]
            [jaal.traversal.sort :as sort]))

(defn- wrap-graph-opts
  [g opts]
  (let [out-edges (:out-edges g)]
    (if-let [pfn (:priority-fn opts)]
      (do
        (when-not (ifn? pfn)
          (throw (ex-info ":priority-fn must be a function of [node weight meta]"
                          {:priority-fn pfn})))
        (assoc opts :priority-fn
               (fn [node meta]
                 (pfn node (get-in out-edges [(:parent meta) node]) meta))))
      opts)))

(defn fold-walk
  "Folds over nodes reachable from `from` in graph `g`, accumulating state with
   metadata (`{:depth n, :parent prev-node}`).

   `folder` is `(fn [acc node-id meta])` returning `[control new-acc]` where
   `control` is `:continue`, `:stop` (prune node's successors), or `:halt`
   (abort immediately).

   `opts` (optional map):
   - `:order`       — `:breadth-first` / `:bfs` (default), `:depth-first` / `:dfs`,
                      `:best-first`, or `:random`
   - `:priority-fn` — required for `:best-first`; `(fn [node-id weight meta])`
                      returning a comparable priority (lower visited first)

   Returns `initial` immediately if `from` is not present in `g`."
  ([g from initial folder]
   (fold-walk g from initial folder {}))
  ([g from initial folder opts]
   (if-not (model/has-node? g from)
     initial
     (let [out-edges (:out-edges g)]
       (implicit/fold-walk from
                           #(keys (get out-edges %))
                           initial
                           folder
                           (wrap-graph-opts g opts))))))

(defn walk
  "Walks graph `g` starting from `from` in `order` (`:breadth-first` / `:bfs`,
   `:depth-first` / `:dfs`, `:best-first`, or `:random`).

   Returns a vector of visited node IDs in discovery order, or `[]` if `from`
   is not present in `g`."
  ([g from]
   (walk g from :breadth-first {}))
  ([g from order]
   (walk g from order {}))
  ([g from order opts]
   (persistent!
    (fold-walk g
               from
               (transient [])
               (fn [acc node _meta] [:continue (conj! acc node)])
               (assoc opts :order order)))))

(defn bfs
  "Breadth-first traversal starting from `from`. Returns visited node IDs as a vector."
  ([g from]
   (walk g from :breadth-first {}))
  ([g from opts]
   (walk g from :breadth-first opts)))

(defn dfs
  "Depth-first traversal starting from `from`. Returns visited node IDs as a vector."
  ([g from]
   (walk g from :depth-first {}))
  ([g from opts]
   (walk g from :depth-first opts)))

(defn best-first
  "Priority-guided traversal starting from `from`.
   `priority-fn` is `(fn [node-id edge-weight meta])`; lower priority values
   are visited first."
  ([g from priority-fn]
   (walk g from :best-first {:priority-fn priority-fn}))
  ([g from priority-fn opts]
   (walk g from :best-first (assoc opts :priority-fn priority-fn))))

(defn walk-until
  "Walks graph `g` from `from` in `order`, halting (inclusive) as soon as
   `(pred node-id)` returns truthy. Returns visited node IDs as a vector."
  ([g from order pred]
   (walk-until g from order pred {}))
  ([g from order pred opts]
   (persistent!
    (fold-walk g
               from
               (transient [])
               (fn [acc node _meta]
                 (let [acc' (conj! acc node)]
                   (if (pred node)
                     [:halt acc']
                     [:continue acc'])))
               (assoc opts :order order)))))

(defn find-path
  "Finds a shortest unweighted path from `from` to `to` in graph `g` using BFS.
   Returns a vector `[from ... to]`, or `nil` if unreachable or if either node
   is not present in `g`."
  [g from to]
  (when (and (model/has-node? g from) (model/has-node? g to))
    (if (= from to)
      [from]
      (let [out-edges (:out-edges g)]
        (implicit/find-path from
                            #(keys (get out-edges %))
                            #(= % to))))))

(defn reachable?
  "Returns true if there is a path from `from` to `to` in graph `g`."
  [g from to]
  (some? (find-path g from to)))

(defn random-walk
  "Performs a Markov random walk of up to `steps` transitions starting from `from`.
   May revisit nodes and edges; stops early if a dead-end node is reached.

   `opts` (optional map):
   - `:seed` — optional integer seed for deterministic walk

   Returns `[]` if `from` is not present in `g`, or `[from]` when `steps <= 0`."
  ([g from steps]
   (random-walk g from steps {}))
  ([g from steps opts]
   (when-not (integer? steps)
     (throw (ex-info (str "steps must be an integer, got: " (pr-str steps))
                     {:steps steps})))
   (if-not (model/has-node? g from)
     []
     (let [out-edges (:out-edges g)
           init-st   (when (some? (:seed opts)) (rng/create (:seed opts)))]
       (loop [curr  from
              rem   steps
              trail (transient [from])
              st    init-st]
         (if (<= rem 0)
           (persistent! trail)
           (let [nbrs (vec (keys (get out-edges curr)))]
             (if (empty? nbrs)
               (persistent! trail)
               (let [[nxt st'] (if (some? st)
                                 (rng/rand-nth st nbrs)
                                 [(rand-nth nbrs) nil])]
                 (recur nxt (dec rem) (conj! trail nxt) st'))))))))))

(def ^{:arglists '([g])} topological-sort
  "Kahn's topological sort for directed graphs. See `jaal.traversal.sort/topological-sort`."
  sort/topological-sort)

(def ^{:arglists '([g] [g compare-fn])} lexicographical-topological-sort
  "Deterministic lexicographical topological sort for directed graphs.
   See `jaal.traversal.sort/lexicographical-topological-sort`."
  sort/lexicographical-topological-sort)

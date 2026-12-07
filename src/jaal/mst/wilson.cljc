(ns jaal.mst.wilson
  "Wilson's algorithm for sampling a Uniform Spanning Tree (or Forest on
   disconnected undirected graphs) using loop-erased random walks.

   Expected time complexity: mean hitting time of the graph. Space: O(V)."
  (:require [jaal.connectivity :as conn]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- pick-elem
  [rng-state v]
  (if (some? rng-state)
    (rng/rand-nth rng-state v)
    [(rand-nth v) nil]))

(defn- loop-erased-walk
  "Runs a random walk from `start` until it hits any vertex in `tree-set`,
   recording the latest outgoing pointer `{u next}` (automatically erasing loops)."
  [out-edges start tree-set rng-state]
  (loop [curr     start
         next-map {}
         st       rng-state]
    (if (contains? tree-set curr)
      [next-map st]
      (let [nbrs      (vec (remove #(= % curr) (keys (get out-edges curr))))
            [nxt st'] (pick-elem st nbrs)]
        (recur nxt (assoc next-map curr nxt) st')))))

(defn- trace-and-add
  [out-edges start next-map tree-set unvisited]
  (loop [curr  start
         tset  tree-set
         unvis unvisited
         edges (transient [])]
    (if (contains? tset curr)
      [tset unvis (persistent! edges)]
      (let [nxt (get next-map curr)
            w   (get-in out-edges [curr nxt] 1)]
        (recur nxt
               (conj tset curr)
               (disj unvis curr)
               (conj! edges {:from curr :to nxt :weight w}))))))

(defn- wilson-component
  [out-edges comp preferred-root rng-state]
  (let [root (if (and (some? preferred-root) (some #(= % preferred-root) comp))
               preferred-root
               (first comp))]
    (loop [tset  #{root}
           unvis (disj (set comp) root)
           edges (transient [])
           st    rng-state]
      (if (empty? unvis)
        [(persistent! edges) st]
        (let [[start st1]         (pick-elem st (vec unvis))
              [next-map st2]      (loop-erased-walk out-edges start tset st1)
              [tset' unvis' path] (trace-and-add out-edges start next-map tset unvis)]
          (recur tset' unvis' (reduce conj! edges path) st2))))))

(defn uniform-spanning-tree
  "Samples a Uniform Spanning Tree (or Forest on disconnected graphs) of
   undirected graph `g` via Wilson's loop-erased random walk algorithm.

   `opts` (optional map):
   - `:root` — preferred root node (used for its component)
   - `:seed` — optional integer seed for deterministic sampling
   - `:zero` — weight identity for `:total-weight` (default `0`)
   - `:add`  — weight addition fn (default `+`)

   Returns `{:edges [{:from u :to v :weight w} ...], :total-weight sum, :algorithm :wilson}`.
   Throws if `g` is directed."
  ([g]
   (uniform-spanning-tree g {}))
  ([g opts]
   (when-not (model/undirected? g)
     (throw (ex-info "uniform-spanning-tree expects an undirected graph"
                     {:kind (:kind g)})))
   (let [zero   (get opts :zero 0)
         add    (get opts :add +)
         root   (:root opts)
         init-s (when (some? (:seed opts)) (rng/create (:seed opts)))
         out    (:out-edges g)
         comps  (conn/connected-components g)
         [edges _]
         (reduce (fn [[acc st] comp]
                   (if (<= (count comp) 1)
                     [acc st]
                     (let [[ce st'] (wilson-component out comp root st)]
                       [(into acc ce) st'])))
                 [[] init-s]
                 comps)]
     {:edges        edges
      :total-weight (reduce (fn [acc e] (add acc (:weight e))) zero edges)
      :algorithm    :wilson})))

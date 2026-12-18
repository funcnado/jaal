(ns ^:no-doc jaal.pathfinding.impl.bellman-ford
  "Bellman-Ford single-source shortest path algorithm supporting negative edge
   weights and reachable negative-cycle detection.

   Time complexity: O(V * E). Space complexity: O(V)."
  (:require [jaal.model :as model]
            [jaal.pathfinding.path :as path]))

(defn- graph-edges
  [g]
  (for [[u nbrs] (:out-edges g)
        [v w]    nbrs]
    [u v w]))

(defn- relax-pass
  [edges dists parents add cmp]
  (reduce (fn [[ds ps changed?] [u v w]]
            (let [du (get ds u ::inf)]
              (if (= ::inf du)
                [ds ps changed?]
                (let [cand (add du w)
                      dv   (get ds v ::inf)]
                  (if (or (= ::inf dv) (neg? (cmp cand dv)))
                    [(assoc ds v cand) (assoc ps v u) true]
                    [ds ps changed?])))))
          [dists parents false]
          edges))

(defn- detect-negative-cycle?
  [edges dists add cmp]
  (boolean
   (some (fn [[u v w]]
           (let [du (get dists u ::inf)
                 dv (get dists v ::inf)]
             (and (not= ::inf du)
                  (not= ::inf dv)
                  (neg? (cmp (add du w) dv)))))
         edges)))

(defn- run-bellman-ford
  [g from opts]
  (let [zero  (get opts :zero 0)
        add   (get opts :add +)
        cmp   (get opts :compare compare)
        n     (model/order g)
        edges (vec (graph-edges g))]
    (loop [i       0
           dists   {from zero}
           parents {}]
      (if (>= i (dec n))
        (if (detect-negative-cycle? edges dists add cmp)
          :negative-cycle
          {:dists dists :parents parents})
        (let [[dists' parents' changed?] (relax-pass edges dists parents add cmp)]
          (if-not changed?
            {:dists dists' :parents parents'}
            (recur (inc i) dists' parents')))))))

(defn single-source-distances
  "Computes shortest-path distances from `from` to all reachable nodes in `g`,
   supporting negative edge weights.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{node-id distance}`, `{}` if `from` is not in `g`, or
   `:negative-cycle` if a negative-weight cycle is reachable from `from`."
  ([g from]
   (single-source-distances g from {}))
  ([g from opts]
   (if-not (model/has-node? g from)
     {}
     (let [res (run-bellman-ford g from opts)]
       (if (= :negative-cycle res)
         :negative-cycle
         (:dists res))))))

(defn negative-cycle?
  "Returns true if a negative-weight cycle is reachable from `from` in `g`."
  ([g from]
   (negative-cycle? g from {}))
  ([g from opts]
   (= :negative-cycle (single-source-distances g from opts))))

(defn- extract-negative-cycle
  "Given predecessor map `parents`, a vertex `x` relaxed on the `n`-th pass,
   and graph `g`, extracts a simple negative-weight cycle `{:nodes [v0 ... v0], :weight total}`."
  [g parents x n zero add]
  (let [in-cycle (loop [i 0 cur x]
                   (if (< i n)
                     (recur (inc i) (get parents cur))
                     cur))
        rev-cyc  (loop [cur (get parents in-cycle)
                        acc [in-cycle]]
                   (if (= cur in-cycle)
                     (conj acc in-cycle)
                     (recur (get parents cur) (conj acc cur))))
        cyc      (vec (rseq rev-cyc))
        weight   (loop [i 0 acc zero]
                   (if (< i (dec (count cyc)))
                     (let [u (nth cyc i)
                           v (nth cyc (inc i))
                           w (get-in g [:out-edges u v])]
                       (recur (inc i) (add acc w)))
                     acc))]
    (path/make-path cyc weight)))

(defn negative-cycle
  "Finds a simple negative-weight cycle in `g` using Bellman-Ford, returning
   `{:nodes [v0 v1 ... v0], :weight total}` or `nil` if no negative-weight cycle
   exists.

   - 1-arity `(negative-cycle g)`: searches the entire graph (virtual 0-weight
     super-source connected to every vertex).
   - 2-arity / 3-arity `(negative-cycle g from)` / `(negative-cycle g from opts)`:
     searches only cycles reachable from `from` (pass `from` as `nil` to search
     the entire graph with custom `opts`).

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Time complexity: O(V * E). Space complexity: O(V)."
  ([g]
   (negative-cycle g nil {}))
  ([g from]
   (negative-cycle g from {}))
  ([g from opts]
   (let [n (model/order g)]
     (when (and (pos? n)
                (or (nil? from) (model/has-node? g from)))
       (let [zero       (get opts :zero 0)
             add        (get opts :add +)
             cmp        (get opts :compare compare)
             edges      (vec (graph-edges g))
             init-dists (if (some? from)
                          {from zero}
                          (zipmap (keys (:nodes g)) (repeat zero)))]
         (loop [i       0
                dists   init-dists
                parents {}]
           (if (< i (dec n))
             (let [[dists' parents' changed?] (relax-pass edges dists parents add cmp)]
               (when changed?
                 (recur (inc i) dists' parents')))
             (let [[_ parents' relaxed-v]
                   (reduce (fn [[ds ps rv] [u v w]]
                             (let [du (get ds u ::inf)]
                               (if (= ::inf du)
                                 [ds ps rv]
                                 (let [cand (add du w)
                                       dv   (get ds v ::inf)]
                                   (if (or (= ::inf dv) (neg? (cmp cand dv)))
                                     [(assoc ds v cand) (assoc ps v u) v]
                                     [ds ps rv])))))
                           [dists parents ::none]
                           edges)]
               (when (not= ::none relaxed-v)
                 (extract-negative-cycle g parents' relaxed-v n zero add))))))))))

(defn shortest-path
  "Finds the shortest path from `from` to `to` in `g`, supporting negative edge
   weights.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns:
   - `{:nodes [from ... to], :weight total}` if a shortest path exists
   - `nil` if `to` is unreachable (or either endpoint is absent)
   - `:negative-cycle` if a negative-weight cycle is reachable from `from`"
  ([g from to]
   (shortest-path g from to {}))
  ([g from to opts]
   (when (and (model/has-node? g from) (model/has-node? g to))
     (let [res (run-bellman-ford g from opts)]
       (if (= :negative-cycle res)
         :negative-cycle
         (let [dist (get (:dists res) to ::inf)]
           (when (not= ::inf dist)
             (path/make-path (path/reconstruct-nodes (:parents res) from to) dist))))))))

(defn implicit-shortest-path
  "Finds a shortest path in an implicit weighted graph using Bellman-Ford,
   supporting negative edge weights and negative-cycle detection.

   - `from`: starting state
   - `successors-fn`: `(fn [state])` returning a sequence of `[next-state weight]` pairs
   - `goal-pred`: `(fn [state])` returning truthy for goal states
   - `opts` (optional map):
       - `:zero`           — weight identity (default `0`)
       - `:add`            — weight addition fn (default `+`)
       - `:compare`        — 3-way weight comparator (default `compare`)
       - `:key-fn`         — state deduplication key fn (default `identity`)
       - `:max-iterations` — upper bound on relaxation passes before declaring a
                             negative cycle (default `1000`)

   Relaxes until convergence so negative weights always yield the true optimal
   goal path. Returns `{:nodes [from ... goal], :weight total}`, `nil` if no
   goal is reachable, or `:negative-cycle` if distances keep decreasing past
   `:max-iterations`."
  ([from successors-fn goal-pred]
   (implicit-shortest-path from successors-fn goal-pred {}))
  ([from successors-fn goal-pred opts]
   (let [zero     (get opts :zero 0)
         add      (get opts :add +)
         cmp      (get opts :compare compare)
         key-fn   (get opts :key-fn identity)
         max-iter (get opts :max-iterations 1000)
         start-k  (key-fn from)]
     (loop [iter    0
            ;; {key [state dist]}
            dists   {start-k [from zero]}
            parents {}]
       (let [[dists' parents' changed?]
             (reduce-kv
              (fn [[ds ps ch?] _k [state dist-u]]
                (reduce (fn [[d2 p2 c2] [nxt w]]
                          (let [nk   (key-fn nxt)
                                cand (add dist-u w)
                                prev (get d2 nk)]
                            (if (or (nil? prev) (neg? (cmp cand (second prev))))
                              [(assoc d2 nk [nxt cand]) (assoc p2 nk state) true]
                              [d2 p2 c2])))
                        [ds ps ch?]
                        (successors-fn state)))
              [dists parents false]
              dists)]
         (cond
           (not changed?)
           ;; Converged: pick minimum-distance goal state
           (let [best-goal (reduce-kv
                            (fn [best _k [state dist]]
                              (if (goal-pred state)
                                (if (or (nil? best) (neg? (cmp dist (second best))))
                                  [state dist]
                                  best)
                                best))
                            nil
                            dists')]
             (when-let [[goal-state goal-dist] best-goal]
               (let [nodes (loop [c   goal-state
                                  acc (list goal-state)]
                             (let [ck (key-fn c)]
                               (if (contains? parents' ck)
                                 (let [p (get parents' ck)]
                                   (recur p (conj acc p)))
                                 (vec acc))))]
                 (path/make-path nodes goal-dist))))

           (>= iter max-iter)
           :negative-cycle

           :else
           (recur (inc iter) dists' parents')))))))

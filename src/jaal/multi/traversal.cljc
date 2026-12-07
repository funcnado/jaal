(ns jaal.multi.traversal
  "Edge-ID aware graph traversals for `MultiGraph`: `bfs`, `dfs`, and `fold-walk`.

   Each physical edge (`edge-id`) is traversed at most once, even when parallel
   edges connect the same pair of vertices."
  (:require [jaal.internal.queue :as q]
            [jaal.multi.model :as m]))

(defn bfs
  "Breadth-first search on `MultiGraph` `mg` starting from `source`, returning a
   vector of visited node IDs in discovery order (or `[]` if `source` is absent).

   Tracks both visited nodes and visited edge IDs so parallel edges are handled
   cleanly. O(V + E)."
  [mg source]
  (if-not (m/has-node? mg source)
    []
    (loop [frontier (q/enqueue q/empty-queue source)
           vis-n    #{source}
           vis-e    #{}
           result   (transient [])]
      (if-let [[u rest-q] (q/dequeue frontier)]
        (let [[q' vn' ve']
              (reduce (fn [[qa vn ve] {:keys [node edge-id]}]
                        (if (contains? ve edge-id)
                          [qa vn ve]
                          (let [ve1 (conj ve edge-id)]
                            (if (contains? vn node)
                              [qa vn ve1]
                              [(q/enqueue qa node) (conj vn node) ve1]))))
                      [rest-q vis-n vis-e]
                      (m/successors mg u))]
          (recur q' vn' ve' (conj! result u)))
        (persistent! result)))))

(defn dfs
  "Iterative depth-first search (pre-order) on `MultiGraph` `mg` starting from
   `source`, returning a vector of visited node IDs (or `[]` if `source` absent).

   Stack-safe and edge-ID aware. O(V + E)."
  [mg source]
  (if-not (m/has-node? mg source)
    []
    (loop [stack  [source]
           vis-n  #{}
           vis-e  #{}
           result (transient [])]
      (if (empty? stack)
        (persistent! result)
        (let [u       (peek stack)
              rest-st (pop stack)]
          (if (contains? vis-n u)
            (recur rest-st vis-n vis-e result)
            (let [vn1 (conj vis-n u)
                  ;; Push successors in reverse so lowest edge-id is popped first
                  [st' ve']
                  (reduce (fn [[st ve] {:keys [node edge-id]}]
                            (if (contains? ve edge-id)
                              [st ve]
                              (let [ve1 (conj ve edge-id)]
                                (if (contains? vn1 node)
                                  [st ve1]
                                  [(conj st node) ve1]))))
                          [rest-st vis-e]
                          (rseq (m/successors mg u)))]
              (recur st' vn1 ve' (conj! result u)))))))))

(defn fold-walk
  "Edge-ID aware stateful traversal over `MultiGraph` `mg` starting from `from`.

   `folder` is `(fn [acc node-id meta])` returning `[control new-acc]` where:
   - `control` is `:continue`, `:stop` (prune successors of this visit), or `:halt`
   - `meta` is `{:depth d, :parent prev-node, :edge-id eid, :edge-data data}`
     (`:parent`, `:edge-id`, and `:edge-data` are `nil` at `from`).

   `opts` (optional map):
   - `:order` — `:bfs` / `:breadth-first` (default) or `:dfs` / `:depth-first`

   Each physical edge (`edge-id`) is traversed at most once, so parallel edges
   leading to the same target are each delivered with their distinct `:edge-id`.
   Returns `initial` immediately if `from` is absent."
  ([mg from initial folder]
   (fold-walk mg from initial folder {}))
  ([mg from initial folder opts]
   (let [order (get opts :order :bfs)]
     (when-not (contains? #{:bfs :breadth-first :dfs :depth-first} order)
       (throw (ex-info (str "Unknown traversal :order: " (pr-str order))
                       {:order order})))
     (if-not (m/has-node? mg from)
       initial
       (let [bfs? (contains? #{:bfs :breadth-first} order)]
         (loop [frontier (if bfs?
                           (q/enqueue q/empty-queue [from nil nil nil 0])
                           [[from nil nil nil 0]])
                vis-e    #{}
                acc      initial]
           (let [popped (if bfs?
                          (q/dequeue frontier)
                          (when (seq frontier) [(peek frontier) (pop frontier)]))]
             (if-not popped
               acc
               (let [[[u parent eid edata depth] rest-f] popped
                     meta {:depth depth :parent parent :edge-id eid :edge-data edata}
                     [ctrl acc'] (folder acc u meta)]
                 (case ctrl
                   :halt acc'
                   :stop (recur rest-f vis-e acc')
                   :continue
                   (let [succs (m/successors mg u)
                         iter  (if bfs? succs (rseq succs))
                         [f' ve']
                         (reduce (fn [[fr ve] {:keys [node edge-id data]}]
                                   (if (contains? ve edge-id)
                                     [fr ve]
                                     [(if bfs?
                                        (q/enqueue fr [node u edge-id data (inc depth)])
                                        (conj fr [node u edge-id data (inc depth)]))
                                      (conj ve edge-id)]))
                                 [rest-f vis-e]
                                 iter)]
                     (recur f' ve' acc'))
                   (throw (ex-info (str "Unknown fold-walk control: " (pr-str ctrl))
                                   {:control ctrl}))))))))))))

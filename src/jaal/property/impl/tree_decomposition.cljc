(ns ^:no-doc jaal.property.impl.tree-decomposition
  "Tree decomposition construction and validation, plus treewidth upper bounds.

   A tree decomposition is represented as a plain map:
   `{:bags {bag-id #{v ...}}, :tree <undirected Graph>, :width w}`."
  (:require [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.property.structure :as structure]))

(defn- symmetric-adj
  "Loopless symmetric adjacency `{u #{nbrs}}` for undirected or directed graphs."
  [g]
  (let [undir? (model/undirected? g)]
    (reduce-kv (fn [m u _]
                 (let [out-n (keys (get-in g [:out-edges u]))
                       nbrs  (if undir?
                               (set out-n)
                               (into (set out-n) (keys (get-in g [:in-edges u]))))]
                   (assoc m u (disj nbrs u))))
               {}
               (:nodes g))))

(defn- count-fill-edges
  [adj nbrs]
  (let [nv (vec nbrs)
        k  (count nv)]
    (loop [i    0
           fill 0]
      (if (>= i k)
        fill
        (let [u  (nth nv i)
              un (get adj u #{})
              f' (loop [j (inc i)
                        f fill]
                   (if (>= j k)
                     f
                     (recur (inc j) (if (contains? un (nth nv j)) f (inc f)))))]
          (recur (inc i) f'))))))

(defn- pick-elimination-vertex
  [adj remaining heuristic]
  (first
   (reduce (fn [[best-u best-s :as best] u]
             (let [nbrs  (get adj u #{})
                   score (if (= heuristic :min-fill)
                           (count-fill-edges adj nbrs)
                           (count nbrs))]
               (if (or (nil? best-u) (< score best-s))
                 [u score]
                 best)))
           [nil nil]
           remaining)))

(defn- eliminate-vertex
  "Removes `v` from `adj` and makes its neighbors `nbrs` a clique."
  [adj v nbrs]
  (let [adj1 (dissoc adj v)
        adj2 (reduce (fn [m u] (update m u disj v)) adj1 nbrs)]
    (reduce (fn [m u]
              (update m u into (disj nbrs u)))
            adj2
            nbrs)))

(defn tree-decomposition
  "Constructs a valid tree decomposition of `g` via heuristic vertex elimination.

   `opts` (optional map):
   - `:heuristic` — `:min-degree` (default) or `:min-fill`

   Returns `{:bags {idx #{...}}, :tree <undirected Graph>, :width w}`.
   Time complexity: O(V^2) for `:min-degree`, O(V^3) for `:min-fill`."
  ([g]
   (tree-decomposition g {}))
  ([g opts]
   (let [heuristic (get opts :heuristic :min-degree)]
     (when-not (contains? #{:min-degree :min-fill} heuristic)
       (throw (ex-info (str "Expected :heuristic :min-degree or :min-fill, got: " (pr-str heuristic))
                       {:heuristic heuristic})))
     (let [adj0 (symmetric-adj g)
           n    (count adj0)]
       (if (zero? n)
         {:bags {} :tree (model/undirected) :width 0}
         ;; Eliminate vertices, recording [v nbrs] at each step
         (let [steps (loop [adj adj0
                            rem (set (keys adj0))
                            acc []]
                       (if (empty? rem)
                         acc
                         (let [v    (pick-elimination-vertex adj rem heuristic)
                               nbrs (get adj v #{})
                               adj' (eliminate-vertex adj v nbrs)]
                           (recur adj' (disj rem v) (conj acc [v nbrs])))))
               pos   (into {} (map-indexed (fn [i [v _]] [v i]) steps))
               bags  (into {} (map-indexed (fn [i [v nbrs]] [i (conj nbrs v)]) steps))
               ;; Build tree: connect bag i to earliest-eliminated neighbor bag j > i
               tree0 (reduce (fn [t i] (model/add-node t i)) (model/undirected) (range n))
               [tree1 roots]
               (reduce (fn [[t rs] i]
                         (let [[_ nbrs] (nth steps i)]
                           (if (seq nbrs)
                             (let [j (reduce min (map pos nbrs))]
                               [(model/add-edge t i j 1) rs])
                             [t (conj rs i)])))
                       [tree0 []]
                       (range n))
               ;; Connect disjoint component roots into a single tree
               tree2 (reduce (fn [t [r1 r2]] (model/add-edge t r1 r2 1))
                             tree1
                             (partition 2 1 roots))
               width (max 0 (dec (reduce max 0 (map count (vals bags)))))]
           {:bags  bags
            :tree  tree2
            :width width}))))))

(defn treewidth-upper-bound
  "Returns a heuristic upper bound on the treewidth of `g` using elimination
   ordering (`:heuristic` `:min-degree` or `:min-fill`)."
  ([g]
   (treewidth-upper-bound g {}))
  ([g opts]
   (:width (tree-decomposition g opts))))

(defn- induced-connected?
  [tree bag-set]
  (if (<= (count bag-set) 1)
    true
    (let [start   (first bag-set)
          visited (loop [frontier (q/enqueue q/empty-queue start)
                         vis      #{start}]
                    (if-let [[u rest-q] (q/dequeue frontier)]
                      (let [[q' v'] (reduce (fn [[qa va] nb]
                                              (if (and (contains? bag-set nb)
                                                       (not (contains? va nb)))
                                                [(q/enqueue qa nb) (conj va nb)]
                                                [qa va]))
                                            [rest-q vis]
                                            (keys (get-in tree [:out-edges u])))]
                        (recur q' v'))
                      vis))]
      (= (count visited) (count bag-set)))))

(defn valid?
  "Verifies that `td` (`{:bags ... :tree ... :width ...}`) is a valid tree
   decomposition of graph `g`:
   1. `:tree` is an undirected tree on the bag IDs (empty if `g` is empty)
   2. Vertex coverage: union of all bags equals the vertex set of `g`
   3. Edge coverage: every edge `(u, v)` of `g` is contained in some bag
   4. Running intersection: bags containing any vertex `v` induce a connected subtree
   5. Width equals `max(0, max(|bag|) - 1)`"
  [{:keys [bags tree width]} g]
  (let [nodes   (set (keys (:nodes g)))
        bag-ids (set (keys bags))]
    (if (empty? nodes)
      (and (empty? bags) (zero? (model/order tree)) (zero? width))
      (let [expected-w (max 0 (dec (reduce max 0 (map count (vals bags)))))
            tree-ok?   (and (= bag-ids (set (keys (:nodes tree))))
                            (structure/tree? tree))
            covered    (reduce into #{} (vals bags))
            vert-ok?   (= covered nodes)
            edge-ok?   (and vert-ok?
                            (every? (fn [[u nbrs]]
                                      (every? (fn [v]
                                                (some #(and (contains? % u) (contains? % v))
                                                      (vals bags)))
                                              (keys nbrs)))
                                    (:out-edges g)))
            ri-ok?     (and edge-ok?
                            (every? (fn [v]
                                      (let [bset (reduce-kv (fn [s bid bag]
                                                              (if (contains? bag v) (conj s bid) s))
                                                            #{}
                                                            bags)]
                                        (induced-connected? tree bset)))
                                    nodes))]
        (and tree-ok? (= width expected-w) vert-ok? edge-ok? ri-ok?)))))

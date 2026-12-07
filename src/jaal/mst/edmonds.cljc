(ns jaal.mst.edmonds
  "Chu-Liu/Edmonds' algorithm for Minimum Spanning Arborescence (MSA) in
   directed graphs.

   Finds a minimum-weight directed spanning tree rooted at `root` such that
   every vertex is reachable from `root`.

   Time complexity: O(V * E). Space complexity: O(V + E)."
  (:require [jaal.model :as model]))

(defn- best-incoming-edges
  "For every node `v != root`, finds the minimum-weight incoming edge (ignoring
   self-loops). Returns `{v {:from u :to v :weight w}}`."
  [g root cmp]
  (let [in-edges (:in-edges g)]
    (reduce (fn [acc v]
              (if (= v root)
                acc
                (let [ins (dissoc (get in-edges v {}) v)]
                  (if (empty? ins)
                    acc
                    (let [[best-u best-w]
                          (reduce-kv (fn [[bu bw :as cur] u w]
                                       (if (or (nil? cur) (neg? (cmp w bw)))
                                         [u w]
                                         cur))
                                     nil
                                     ins)]
                      (assoc acc v {:from best-u :to v :weight best-w}))))))
            {}
            (keys (:nodes g)))))

(defn- find-cycle
  "Finds a directed cycle in the functional graph defined by `best-in`, or `nil`
   if acyclic."
  [best-in nodes]
  (loop [rem     nodes
         visited #{}]
    (when-let [start (first rem)]
      (if (contains? visited start)
        (recur (rest rem) visited)
        (let [[cycle seen]
              (loop [curr  start
                     path  []
                     index {}]
                (cond
                  (contains? index curr)
                  [(subvec path (get index curr)) (into visited path)]

                  (or (contains? visited curr) (not (contains? best-in curr)))
                  [nil (into visited (conj path curr))]

                  :else
                  (recur (:from (get best-in curr))
                         (conj path curr)
                         (assoc index curr (count path)))))]
          (if cycle
            cycle
            (recur (rest rem) seen)))))))

(defn- add-min-edge
  [g mapping u v w orig-edge cmp]
  (if (= u v)
    [g mapping]
    (let [existing (model/edge-data g u v ::missing)]
      (if (or (= ::missing existing) (neg? (cmp w existing)))
        [(model/add-edge g u v w) (assoc mapping [u v] orig-edge)]
        [g mapping]))))

(defn- contract-cycle
  [g cycle best-in super-node cmp sub]
  (let [cycle-set (set cycle)
        g0        (-> (reduce-kv (fn [acc id data]
                                   (if (contains? cycle-set id)
                                     acc
                                     (model/add-node acc id data)))
                                 (model/directed)
                                 (:nodes g))
                      (model/add-node super-node {:cycle cycle}))
        [g' mapping]
        (reduce-kv
         (fn [[acc mp] u nbrs]
           (reduce-kv
            (fn [[a m] v w]
              (let [u-in (contains? cycle-set u)
                    v-in (contains? cycle-set v)
                    orig {:from u :to v :weight w}]
                (cond
                  (and u-in v-in) [a m]
                  u-in            (add-min-edge a m super-node v w orig cmp)
                  v-in            (add-min-edge a m u super-node
                                                (sub w (:weight (get best-in v)))
                                                orig cmp)
                  :else           (add-min-edge a m u v w orig cmp))))
            [acc mp]
            nbrs))
         [g0 {}]
         (:out-edges g))]
    {:graph      g'
     :super-node super-node
     :cycle      cycle
     :mapping    mapping}))

(defn- expand-cycle
  [contracted-edges {:keys [super-node cycle mapping]} best-in]
  (let [entry-contracted (first (filter #(= super-node (:to %)) contracted-edges))
        entry-orig       (when entry-contracted
                           (get mapping [(:from entry-contracted) super-node]))
        bypass-node      (:to entry-orig)
        restored         (mapv (fn [e]
                                 (cond
                                   (= super-node (:to e))   entry-orig
                                   (= super-node (:from e)) (get mapping [super-node (:to e)])
                                   :else                    e))
                               contracted-edges)
        cycle-edges      (keep (fn [node]
                                 (let [e (get best-in node)]
                                   (when (not= (:to e) bypass-node) e)))
                               cycle)]
    (into restored cycle-edges)))

(defn- solve
  [g root cmp sub depth]
  (let [nodes   (vec (keys (:nodes g)))
        best-in (best-incoming-edges g root cmp)]
    ;; Every non-root node must have at least one incoming edge
    (when (every? #(or (= % root) (contains? best-in %)) nodes)
      (if-let [cycle (find-cycle best-in nodes)]
        (let [super-node [::super-node depth]
              info       (contract-cycle g cycle best-in super-node cmp sub)]
          (when-let [contracted-edges (solve (:graph info) root cmp sub (inc depth))]
            (expand-cycle contracted-edges info best-in)))
        (vec (vals best-in))))))

(defn minimum-arborescence
  "Computes the Minimum Spanning Arborescence (MSA) of directed graph `g`
   rooted at `root` using Chu-Liu/Edmonds' algorithm.

   `opts` (optional map):
   - `:zero`     — weight identity (default `0`)
   - `:add`      — weight addition for total (default `+`)
   - `:subtract` — weight subtraction for cycle reweighting (default `-`)
   - `:compare`  — 3-way weight comparator (default `compare`)

   Returns `{:edges [{:from u :to v :weight w} ...], :total-weight sum, :root root, :algorithm :edmonds}`,
   or `nil` if `root` is absent or not all vertices are reachable from `root`.
   Throws if `g` is undirected."
  ([g root]
   (minimum-arborescence g root {}))
  ([g root opts]
   (when-not (model/directed? g)
     (throw (ex-info "minimum-arborescence expects a directed graph"
                     {:kind (:kind g)})))
   (when (model/has-node? g root)
     (let [zero (get opts :zero 0)
           add  (get opts :add +)
           sub  (get opts :subtract -)
           cmp  (get opts :compare compare)]
       (when-let [edges (solve g root cmp sub 0)]
         {:edges        edges
          :total-weight (reduce (fn [acc e] (add acc (:weight e))) zero edges)
          :root         root
          :algorithm    :edmonds})))))

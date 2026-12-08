(ns jaal.mst
  "Minimum and Maximum Spanning Tree / Forest algorithms:
   - `kruskal` (undirected, O(E log E))
   - `prim` (undirected, O(E log V))
   - `boruvka` (undirected, O(E log V))
   - `maximum-spanning-tree` (undirected, O(E log E))
   - `minimum-arborescence` (directed Chu-Liu/Edmonds, O(V * E))
   - `uniform-spanning-tree` (undirected Wilson's LERW)"
  (:require [jaal.disjoint-set :as dsu]
            [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]
            [jaal.mst.edmonds :as edmonds]
            [jaal.mst.wilson :as wilson]))

(defn- ensure-undirected!
  [g fn-name]
  (when-not (model/undirected? g)
    (throw (ex-info (str fn-name " expects an undirected graph")
                    {:kind (:kind g)}))))

(defn- unique-simple-edges
  "Extracts unique undirected non-loop edges as `{:from u :to v :weight w}`."
  [g]
  (loop [entries (seq (:out-edges g))
         seen    #{}
         acc     (transient [])]
    (if-let [[u nbrs] (first entries)]
      (let [[seen' acc']
            (reduce-kv (fn [[s a] v w]
                         (if (= u v)
                           [s a]
                           (let [pair (hash-set u v)]
                             (if (contains? s pair)
                               [s a]
                               [(conj s pair)
                                (conj! a {:from u :to v :weight w})]))))
                       [seen acc]
                       nbrs)]
        (recur (rest entries) seen' acc'))
      (persistent! acc))))

(defn- make-result
  [edges algorithm zero add]
  {:edges        edges
   :total-weight (reduce (fn [acc e] (add acc (:weight e))) zero edges)
   :algorithm    algorithm})

;; =============================================================================
;; Kruskal's Algorithm
;; =============================================================================

(defn kruskal
  "Computes a Minimum Spanning Tree (or Forest on disconnected graphs) of
   undirected graph `g` using Kruskal's algorithm with `jaal.disjoint-set`.

   `opts` (optional map): `:compare` (`compare`), `:zero` (`0`), `:add` (`+`).
   Returns `{:edges [{:from u :to v :weight w} ...], :total-weight sum, :algorithm :kruskal}`.

   Time complexity: O(E log E). Space complexity: O(V + E)."
  ([g]
   (kruskal g {}))
  ([g opts]
   (ensure-undirected! g "kruskal")
   (let [cmp    (get opts :compare compare)
         zero   (get opts :zero 0)
         add    (get opts :add +)
         algo   (get opts :algorithm :kruskal)
         edges  (sort (fn [e1 e2] (cmp (:weight e1) (:weight e2)))
                      (unique-simple-edges g))
         dsu0   (reduce dsu/add (dsu/disjoint-set) (keys (:nodes g)))
         [_ mst-edges]
         (reduce (fn [[d acc] {:keys [from to] :as edge}]
                   (let [[d1 r1] (dsu/find d from)
                         [d2 r2] (dsu/find d1 to)]
                     (if (= r1 r2)
                       [d2 acc]
                       [(dsu/union d2 r1 r2) (conj! acc edge)])))
                 [dsu0 (transient [])]
                 edges)]
     (make-result (persistent! mst-edges) algo zero add))))

(defn maximum-spanning-tree
  "Computes a Maximum Spanning Tree (or Forest) of undirected graph `g`.
   `opts` (optional map): `:compare` (`compare`), `:zero` (`0`), `:add` (`+`)."
  ([g]
   (maximum-spanning-tree g {}))
  ([g opts]
   (let [cmp (get opts :compare compare)]
     (kruskal g (assoc opts
                       :compare   (fn [a b] (cmp b a))
                       :algorithm :maximum-spanning-tree)))))

;; =============================================================================
;; Prim's Algorithm
;; =============================================================================

(defn- push-incident-edges
  [heap out u visited]
  (reduce-kv (fn [h v w]
               (if (or (= u v) (contains? visited v))
                 h
                 (pq/push h [w u v])))
             heap
             (get out u {})))

(defn prim
  "Computes a Minimum Spanning Tree (or Forest on disconnected graphs) of
   undirected graph `g` using Prim's algorithm with `jaal.internal.pairing-heap`.

   `opts` (optional map):
   - `:from`    — optional starting node (preferred first component root)
   - `:compare` — 3-way weight comparator (default `compare`)
   - `:zero`    — weight identity (default `0`)
   - `:add`     — weight addition (default `+`)

   Returns `{:edges [...], :total-weight sum, :algorithm :prim}`.
   Time complexity: O(E log V). Space complexity: O(V + E)."
  ([g]
   (prim g {}))
  ([g opts]
   (ensure-undirected! g "prim")
   (let [cmp      (get opts :compare compare)
         zero     (get opts :zero 0)
         add      (get opts :add +)
         start    (:from opts)
         out      (:out-edges g)
         all-ns   (let [ks (keys (:nodes g))]
                    (if (and (some? start) (model/has-node? g start))
                      (cons start (remove #(= % start) ks))
                      ks))
         pq-cmp   (fn [[w1 _ _] [w2 _ _]] (<= (cmp w1 w2) 0))]
     (loop [remaining all-ns
            visited   #{}
            mst-edges (transient [])]
       (if-let [seed (first remaining)]
         (if (contains? visited seed)
           (recur (rest remaining) visited mst-edges)
           (let [vis0  (conj visited seed)
                 heap0 (push-incident-edges (pq/heap pq-cmp) out seed vis0)
                 [vis' edges']
                 (loop [h   heap0
                        vis vis0
                        acc mst-edges]
                   (if-let [[[w u v] h'] (pq/pop h)]
                     (if (contains? vis v)
                       (recur h' vis acc)
                       (let [vis1 (conj vis v)
                             h1   (push-incident-edges h' out v vis1)]
                         (recur h1 vis1 (conj! acc {:from u :to v :weight w}))))
                     [vis acc]))]
             (recur (rest remaining) vis' edges')))
         (make-result (persistent! mst-edges) :prim zero add))))))

;; =============================================================================
;; Borůvka's Algorithm
;; =============================================================================

(defn boruvka
  "Computes a Minimum Spanning Tree (or Forest on disconnected graphs) of
   undirected graph `g` using Borůvka's component-merging algorithm.

   `opts` (optional map): `:compare` (`compare`), `:zero` (`0`), `:add` (`+`).
   Returns `{:edges [...], :total-weight sum, :algorithm :boruvka}`.

   Time complexity: O(E log V). Space complexity: O(V + E)."
  ([g]
   (boruvka g {}))
  ([g opts]
   (ensure-undirected! g "boruvka")
   (let [cmp   (get opts :compare compare)
         zero  (get opts :zero 0)
         add   (get opts :add +)
         edges (unique-simple-edges g)
         dsu0  (reduce dsu/add (dsu/disjoint-set) (keys (:nodes g)))]
     (loop [d   dsu0
            mst (transient [])]
       ;; For each component root, find its cheapest outgoing edge
       (let [[d1 cheapest]
             (reduce (fn [[d-acc ch] {:keys [from to weight] :as edge}]
                       (let [[d' r1]  (dsu/find d-acc from)
                             [d'' r2] (dsu/find d' to)]
                         (if (= r1 r2)
                           [d'' ch]
                           (let [upd (fn [m r]
                                       (let [prev (get m r)]
                                         (if (or (nil? prev)
                                                 (neg? (cmp weight (:weight prev))))
                                           (assoc m r edge)
                                           m)))]
                             [d'' (-> ch (upd r1) (upd r2))]))))
                     [d {}]
                     edges)]
         (if (empty? cheapest)
           (make-result (persistent! mst) :boruvka zero add)
           ;; Merge selected edges (DSU check prevents cycles on equal-weight ties)
           (let [[d2 mst' merged?]
                 (reduce (fn [[d-acc m-acc chg?] {:keys [from to] :as edge}]
                           (let [[d' r1]  (dsu/find d-acc from)
                                 [d'' r2] (dsu/find d' to)]
                             (if (= r1 r2)
                               [d'' m-acc chg?]
                               [(dsu/union d'' r1 r2) (conj! m-acc edge) true])))
                         [d1 mst false]
                         (vals cheapest))]
             (if merged?
               (recur d2 mst')
               (make-result (persistent! mst') :boruvka zero add)))))))))

;; Re-exports for Directed MSA and Uniform Spanning Tree
(def ^{:arglists '([g root] [g root opts])} minimum-arborescence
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
  edmonds/minimum-arborescence)

(def ^{:arglists '([g] [g opts])} uniform-spanning-tree
  "Samples a Uniform Spanning Tree (or Forest on disconnected graphs) of
   undirected graph `g` via Wilson's loop-erased random walk algorithm.

   `opts` (optional map):
   - `:root` — preferred root node (used for its component)
   - `:seed` — optional integer seed for deterministic sampling
   - `:zero` — weight identity for `:total-weight` (default `0`)
   - `:add`  — weight addition fn (default `+`)

   Returns `{:edges [{:from u :to v :weight w} ...], :total-weight sum, :algorithm :wilson}`.
   Throws if `g` is directed."
  wilson/uniform-spanning-tree)

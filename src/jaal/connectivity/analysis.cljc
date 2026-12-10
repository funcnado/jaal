(ns jaal.connectivity.analysis
  "Tarjan's low-link algorithm for finding bridges (cut edges) and
   articulation points (cut vertices) in undirected graphs.

   Implemented iteratively for O(V + E) time and stack safety on deep graphs."
  (:require [jaal.csr :as csr]
            [jaal.model :as model]))

(defn- csr-bridges-and-ap
  "Iterative primitive-array Tarjan bridge & articulation-point finder on an
   undirected `CSRGraph`. O(V + E)."
  [g]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off)   (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt)   (:out-targets g)
        #?(:clj ^ints disc :cljs disc)         (csr/make-ints n)
        #?(:clj ^ints low :cljs low)           (csr/make-ints n)
        #?(:clj ^ints par :cljs par)           (csr/make-ints n)
        #?(:clj ^ints children :cljs children) (csr/make-ints n)
        #?(:clj ^ints v-stk :cljs v-stk)       (csr/make-ints n)
        #?(:clj ^ints k-stk :cljs k-stk)       (csr/make-ints n)
        #?(:clj ^bytes is-ap :cljs is-ap)      (csr/make-bytes n)]
    (loop [i 0]
      (when (< i n)
        (aset disc i (int -1))
        (aset par i (int -1))
        (recur (inc i))))
    (let [bridges
          (loop [root  0
                 timer 0
                 brs   (transient [])]
            (if (< root n)
              (if (not= (aget disc root) -1)
                (recur (inc root) timer brs)
                (do
                  (aset disc root (int timer))
                  (aset low root (int timer))
                  (aset par root (int -1))
                  (aset children root (int 0))
                  (aset v-stk 0 (int root))
                  (aset k-stk 0 (aget out-off root))
                  (let [[tm' brs']
                        (loop [sp  0
                               tm  (inc timer)
                               out brs]
                          (if (>= sp 0)
                            (let [u  (aget v-stk sp)
                                  k  (aget k-stk sp)
                                  hi (aget out-off (inc u))]
                              (if (< k hi)
                                (let [v (aget out-tgt k)
                                      p (aget par u)]
                                  (aset k-stk sp (int (inc k)))
                                  (cond
                                    (or (= v u) (= v p))
                                    (recur sp tm out)

                                    (= (aget disc v) -1)
                                    (do
                                      (aset children u (int (inc (aget children u))))
                                      (aset par v u)
                                      (aset disc v (int tm))
                                      (aset low v (int tm))
                                      (let [sp' (inc sp)]
                                        (aset v-stk sp' v)
                                        (aset k-stk sp' (aget out-off v))
                                        (recur sp' (inc tm) out)))

                                    :else
                                    (let [lu (aget low u)
                                          dv (aget disc v)]
                                      (when (< dv lu)
                                        (aset low u dv))
                                      (recur sp tm out))))
                                ;; Finished u
                                (let [sp' (dec sp)
                                      p   (aget par u)]
                                  (if (= p -1)
                                    (do
                                      (when (>= (aget children u) 2)
                                        (aset is-ap u (byte 1)))
                                      (recur sp' tm out))
                                    (let [lu   (aget low u)
                                          dp   (aget disc p)
                                          lp   (aget low p)
                                          out' (if (> lu dp)
                                                 (conj! out [(if (some? ns) (nth ns p) p)
                                                             (if (some? ns) (nth ns u) u)])
                                                 out)]
                                      (when (< lu lp)
                                        (aset low p lu))
                                      (when (and (not= p root) (>= lu dp))
                                        (aset is-ap p (byte 1)))
                                      (recur sp' tm out'))))))
                            [tm out]))]
                    (recur (inc root) (long tm') brs'))))
              (persistent! brs)))
          ap-set (loop [i 0 s (transient #{})]
                   (if (< i n)
                     (if (not= (aget is-ap i) 0)
                       (recur (inc i) (conj! s (if (some? ns) (nth ns i) i)))
                       (recur (inc i) s))
                     (persistent! s)))]
      {:bridges             bridges
       :articulation-points ap-set})))

(defn- csr-biconnected-components
  "Iterative primitive-array Tarjan biconnected components on an undirected
   `CSRGraph`. O(V + E)."
  [g]
  (let [n       (long (:n g))
        m-bound (max 1 (long (:m g)))
        ns      (:nodes g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^ints disc :cljs disc)       (csr/make-ints n)
        #?(:clj ^ints low :cljs low)         (csr/make-ints n)
        #?(:clj ^ints par :cljs par)         (csr/make-ints n)
        #?(:clj ^ints v-stk :cljs v-stk)     (csr/make-ints n)
        #?(:clj ^ints k-stk :cljs k-stk)     (csr/make-ints n)
        #?(:clj ^ints eu-stk :cljs eu-stk)   (csr/make-ints m-bound)
        #?(:clj ^ints ev-stk :cljs ev-stk)   (csr/make-ints m-bound)]
    (loop [i 0]
      (when (< i n)
        (aset disc i (int -1))
        (aset par i (int -1))
        (recur (inc i))))
    (loop [root   0
           timer  0
           blocks (transient [])]
      (if (< root n)
        (if (not= (aget disc root) -1)
          (recur (inc root) timer blocks)
          (do
            (aset disc root (int timer))
            (aset low root (int timer))
            (aset par root (int -1))
            (aset v-stk 0 (int root))
            (aset k-stk 0 (aget out-off root))
            (let [[tm' blks']
                  (loop [sp   0
                         esp  0
                         tm   (inc timer)
                         blks blocks]
                    (if (>= sp 0)
                      (let [u  (aget v-stk sp)
                            k  (aget k-stk sp)
                            hi (aget out-off (inc u))]
                        (if (< k hi)
                          (let [v (aget out-tgt k)
                                p (aget par u)]
                            (aset k-stk sp (int (inc k)))
                            (cond
                              (or (= v u) (= v p))
                              (recur sp esp tm blks)

                              (= (aget disc v) -1)
                              (do
                                (aset par v u)
                                (aset disc v (int tm))
                                (aset low v (int tm))
                                (aset eu-stk esp u)
                                (aset ev-stk esp v)
                                (let [sp' (inc sp)]
                                  (aset v-stk sp' v)
                                  (aset k-stk sp' (aget out-off v))
                                  (recur sp' (inc esp) (inc tm) blks)))

                              (< (aget disc v) (aget disc u))
                              (let [lu (aget low u)
                                    dv (aget disc v)]
                                (aset eu-stk esp u)
                                (aset ev-stk esp v)
                                (when (< dv lu)
                                  (aset low u dv))
                                (recur sp (inc esp) tm blks))

                              :else
                              (recur sp esp tm blks)))
                          ;; Finished u
                          (let [sp' (dec sp)
                                p   (aget par u)]
                            (if (= p -1)
                              (recur sp' esp tm blks)
                              (let [lu (aget low u)
                                    dp (aget disc p)
                                    lp (aget low p)]
                                (when (< lu lp)
                                  (aset low p lu))
                                (if (>= lu dp)
                                  (let [[esp' vset]
                                        (loop [ep (dec esp) vs (transient #{})]
                                          (if (>= ep 0)
                                            (let [ea  (aget eu-stk ep)
                                                  eb  (aget ev-stk ep)
                                                  vs' (-> vs
                                                          (conj! (if (some? ns) (nth ns ea) ea))
                                                          (conj! (if (some? ns) (nth ns eb) eb)))]
                                              (if (and (= ea p) (= eb u))
                                                [ep (persistent! vs')]
                                                (recur (dec ep) vs')))
                                            [0 (persistent! vs)]))]
                                    (recur sp' (long esp') tm (conj! blks vset)))
                                  (recur sp' esp tm blks)))))))
                      [tm blks]))]
              (recur (inc root) (long tm') blks'))))
        (persistent! blocks)))))

(defn bridges-and-articulation-points
  "Finds all bridges (cut edges) and articulation points (cut vertices) in
   undirected graph `g` using iterative Tarjan DFS.

   Returns `{:bridges [[u v] ...], :articulation-points #{...}}`.
   Throws if `g` is directed.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (let [is-csr? (csr/csr? g)]
    (when-not (if is-csr? (csr/undirected? g) (model/undirected? g))
      (throw (ex-info "bridges-and-articulation-points expects an undirected graph"
                      {:kind (:kind g)})))
    (if is-csr?
      (csr-bridges-and-ap g)
      (let [out (:out-edges g)]
        (loop [remaining (keys (:nodes g))
               timer     0
               disc      {}
               low       {}
               bridges   (transient [])
               ap-set    #{}]
          (if-let [root (first remaining)]
            (if (contains? disc root)
              (recur (rest remaining) timer disc low bridges ap-set)
              ;; Frame: [u parent nbrs-seq child-count]
              (let [root-nbrs (seq (remove #(= % root) (keys (get out root))))
                    [tm ds lw brs aps]
                    (loop [call-stk (list [root ::no-parent root-nbrs 0])
                           tm       (inc timer)
                           ds       (assoc disc root timer)
                           lw       (assoc low root timer)
                           brs      bridges
                           aps      ap-set]
                      (if-let [[u par nbrs children] (first call-stk)]
                        (if-let [v (first nbrs)]
                          (let [rest-nbrs (next nbrs)]
                            (cond
                              (= v par)
                              (recur (conj (rest call-stk) [u par rest-nbrs children])
                                     tm ds lw brs aps)

                              (not (contains? ds v))
                              (let [v-nbrs (seq (remove #(= % v) (keys (get out v))))]
                                (recur (-> (rest call-stk)
                                           (conj [u par rest-nbrs (inc children)])
                                           (conj [v u v-nbrs 0]))
                                       (inc tm)
                                       (assoc ds v tm)
                                       (assoc lw v tm)
                                       brs
                                       aps))

                              :else
                              (recur (conj (rest call-stk) [u par rest-nbrs children])
                                     tm ds
                                     (update lw u min (get ds v))
                                     brs aps)))
                          ;; Finished exploring u: propagate low[u] to parent and check bridge/AP
                          (let [rest-call (rest call-stk)]
                            (if (= par ::no-parent)
                              (let [aps' (if (>= children 2) (conj aps u) aps)]
                                (recur rest-call tm ds lw brs aps'))
                              (let [low-u       (get lw u)
                                    disc-par    (get ds par)
                                    lw'         (update lw par min low-u)
                                    brs'        (if (> low-u disc-par) (conj! brs [par u]) brs)
                                    ;; Only mark non-root parent as AP here; root handled when root pops
                                    par-is-root (= par root)
                                    aps'        (if (and (not par-is-root) (>= low-u disc-par))
                                                  (conj aps par)
                                                  aps)]
                                (recur rest-call tm ds lw' brs' aps')))))
                        [tm ds lw brs aps]))]
                (recur (rest remaining) (long tm) ds lw brs aps)))
            {:bridges             (persistent! bridges)
             :articulation-points ap-set}))))))

(defn bridges
  "Returns a vector of bridge edges `[u v]` in undirected graph `g`."
  [g]
  (:bridges (bridges-and-articulation-points g)))

(defn articulation-points
  "Returns a set of articulation points (cut vertices) in undirected graph `g`."
  [g]
  (:articulation-points (bridges-and-articulation-points g)))

(defn- pop-component-vertices
  [edge-stk stop-edge]
  (loop [stk  edge-stk
         vset (transient #{})]
    (if-let [e (first stk)]
      (let [[a b]  e
            vs'    (-> vset (conj! a) (conj! b))
            rest-s (rest stk)]
        (if (= e stop-edge)
          [rest-s (persistent! vs')]
          (recur rest-s vs')))
      [stk (persistent! vset)])))

(defn biconnected-components
  "Finds all maximal biconnected components (blocks) of undirected graph `g`
   using iterative Tarjan edge-stack DFS.

   Each block is a maximal 2-vertex-connected subgraph (or a single bridge edge),
   returned as a vertex set `#{...}`. Self-loops and isolated vertices (having no
   incident non-loop edges) do not form biconnected components.

   Returns a vector of vertex sets `[#{...} ...]`. Throws if `g` is directed.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (let [is-csr? (csr/csr? g)]
    (when-not (if is-csr? (csr/undirected? g) (model/undirected? g))
      (throw (ex-info "biconnected-components expects an undirected graph"
                      {:kind (:kind g)})))
    (if is-csr?
      (csr-biconnected-components g)
      (let [out (:out-edges g)]
        (loop [remaining (keys (:nodes g))
               timer     0
               disc      {}
               low       {}
               blocks    (transient [])]
          (if-let [root (first remaining)]
            (if (contains? disc root)
              (recur (rest remaining) timer disc low blocks)
              (let [root-nbrs (seq (remove #(= % root) (keys (get out root))))
                    [tm ds lw blks]
                    (loop [call-stk (list [root ::no-parent root-nbrs])
                           edge-stk ()
                           tm       (inc timer)
                           ds       (assoc disc root timer)
                           lw       (assoc low root timer)
                           blks     blocks]
                      (if-let [[u par nbrs] (first call-stk)]
                        (if-let [v (first nbrs)]
                          (let [rest-nbrs (next nbrs)]
                            (cond
                              (= v par)
                              (recur (conj (rest call-stk) [u par rest-nbrs])
                                     edge-stk tm ds lw blks)

                              (not (contains? ds v))
                              (let [v-nbrs (seq (remove #(= % v) (keys (get out v))))]
                                (recur (-> (rest call-stk)
                                           (conj [u par rest-nbrs])
                                           (conj [v u v-nbrs]))
                                       (conj edge-stk [u v])
                                       (inc tm)
                                       (assoc ds v tm)
                                       (assoc lw v tm)
                                       blks))

                              (< (long (get ds v)) (long (get ds u)))
                              (recur (conj (rest call-stk) [u par rest-nbrs])
                                     (conj edge-stk [u v])
                                     tm ds
                                     (update lw u min (get ds v))
                                     blks)

                              :else
                              (recur (conj (rest call-stk) [u par rest-nbrs])
                                     edge-stk tm ds lw blks)))
                          ;; Finished exploring u: propagate low[u] to parent and pop block if low[u] >= disc[par]
                          (let [rest-call (rest call-stk)]
                            (if (= par ::no-parent)
                              (recur rest-call edge-stk tm ds lw blks)
                              (let [low-u    (long (get lw u))
                                    disc-par (long (get ds par))
                                    lw'      (update lw par min low-u)]
                                (if (>= low-u disc-par)
                                  (let [[estk' vset] (pop-component-vertices edge-stk [par u])]
                                    (recur rest-call estk' tm ds lw' (conj! blks vset)))
                                  (recur rest-call edge-stk tm ds lw' blks))))))
                        [tm ds lw blks]))]
                (recur (rest remaining) (long tm) ds lw blks)))
            (persistent! blocks)))))))

(defn block-cut-tree
  "Constructs the block-cut tree (forest for disconnected graphs) of undirected
   graph `g`.

   The tree is a bipartite undirected `Graph` whose nodes are:
   - `[:block i]` with data equal to the `i`-th biconnected component vertex set
   - `[:cut v]` with data equal to articulation point `v`

   An undirected edge connects `[:cut v]` and `[:block i]` whenever articulation
   point `v` belongs to block `i`.

   Returns `{:tree <Graph>, :blocks [#{...} ...], :cut-vertices #{...}}`.
   Throws if `g` is directed.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (let [blocks   (biconnected-components g)
        counts   (reduce (fn [acc b]
                           (reduce (fn [m v] (assoc m v (inc (long (get m v 0)))))
                                   acc
                                   b))
                         {}
                         blocks)
        cuts     (reduce-kv (fn [acc v c]
                              (if (>= (long c) 2) (conj acc v) acc))
                            #{}
                            counts)
        t0       (reduce-kv (fn [gr idx b]
                              (model/add-node gr [:block idx] b))
                            (model/undirected)
                            blocks)
        t1       (reduce (fn [gr v]
                           (model/add-node gr [:cut v] v))
                         t0
                         cuts)
        tree     (reduce-kv (fn [gr idx b]
                              (reduce (fn [gr2 v]
                                        (if (contains? cuts v)
                                          (model/add-edge gr2 [:cut v] [:block idx] 1)
                                          gr2))
                                      gr
                                      b))
                            t1
                            blocks)]
    {:tree         tree
     :blocks       blocks
     :cut-vertices cuts}))

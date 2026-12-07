(ns jaal.property.planarity
  "Exact planarity testing, combinatorial planar embeddings, face extraction,
   and Kuratowski (K5 / K3,3 subdivision) witnesses for undirected graphs.

   Uses biconnected component decomposition + the exact
   Demoucron-Malgrange-Pertuiset (DMP) face-splitting algorithm (O(V^2))."
  (:require [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.property.bipartite :as bipartite]))

;; =============================================================================
;; Simple Graph Helpers & Iterative Biconnected Components
;; =============================================================================

(defn- simple-adj
  "Extracts loopless undirected adjacency `{u #{nbrs}}`."
  [g]
  (reduce-kv (fn [m u _]
               (assoc m u (disj (set (keys (get-in g [:out-edges u]))) u)))
             {}
             (:nodes g)))

(defn- biconnected-blocks
  "Decomposes simple undirected adjacency `adj` into edge-disjoint biconnected
   components (blocks), each represented as a vector of `[u v]` pairs.
   Iterative Tarjan DFS — stack-safe on deep graphs."
  [adj]
  (let [nodes (keys adj)]
    (loop [remaining nodes
           disc      {}
           low       {}
           time      0
           blocks    []]
      (if-let [root (first remaining)]
        (if (contains? disc root)
          (recur (rest remaining) disc low time blocks)
          (let [[disc' low' time' blocks']
                (loop [call-stack [[root nil (seq (get adj root))]]
                       edge-stack []
                       d          (assoc disc root time)
                       l          (assoc low root time)
                       t          (inc time)
                       blks       blocks]
                  (if (empty? call-stack)
                    [d l t blks]
                    (let [[u parent nbrs] (peek call-stack)]
                      (if-let [v (first nbrs)]
                        (let [cs1 (conj (pop call-stack) [u parent (next nbrs)])]
                          (cond
                            (= v parent)
                            (recur cs1 edge-stack d l t blks)

                            (not (contains? d v))
                            (recur (conj cs1 [v u (seq (get adj v))])
                                   (conj edge-stack [u v])
                                   (assoc d v t)
                                   (assoc l v t)
                                   (inc t)
                                   blks)

                            (< (get d v) (get d u))
                            (recur cs1
                                   (conj edge-stack [u v])
                                   d
                                   (assoc l u (min (get l u) (get d v)))
                                   t
                                   blks)

                            :else
                            (recur cs1 edge-stack d l t blks)))
                        ;; Finished exploring all neighbors of u
                        (let [cs1 (pop call-stack)]
                          (if (nil? parent)
                            (recur cs1 edge-stack d l t blks)
                            (let [lu   (get l u)
                                  dp   (get d parent)
                                  l1   (assoc l parent (min (get l parent) lu))]
                              (if (>= lu dp)
                                ;; Pop edges up to and including [parent u]
                                (let [[blk es']
                                      (loop [es  edge-stack
                                             acc []]
                                        (let [e   (peek es)
                                              es1 (pop es)
                                              a1  (conj acc e)]
                                          (if (= e [parent u])
                                            [a1 es1]
                                            (recur es1 a1))))]
                                  (recur cs1 es' d l1 t (conj blks blk)))
                                (recur cs1 edge-stack d l1 t blks)))))))))]
            (recur (rest remaining) disc' low' time' blocks')))
        blocks))))

;; =============================================================================
;; DMP (Demoucron-Malgrange-Pertuiset) Exact Block Embedding
;; =============================================================================

(defn- block-adj
  [edges]
  (reduce (fn [m [u v]]
            (-> m
                (update u (fnil conj #{}) v)
                (update v (fnil conj #{}) u)))
          {}
          edges))

(defn- find-initial-cycle
  "Finds any simple cycle `[v0 v1 ... vk-1]` in 2-connected adjacency `adj`."
  [adj]
  (let [start (first (keys adj))]
    (loop [stack   [[start nil (seq (get adj start))]]
           visited #{start}
           parent  {}]
      (let [[u p nbrs] (peek stack)]
        (if-let [v (first nbrs)]
          (let [st1 (conj (pop stack) [u p (next nbrs)])]
            (cond
              (= v p)
              (recur st1 visited parent)

              (contains? visited v)
              ;; Found cycle: trace from u back to v via parent
              (loop [curr u
                     cyc  [u]]
                (if (= curr v)
                  cyc
                  (let [par (get parent curr)]
                    (recur par (conj cyc par)))))

              :else
              (recur (conj st1 [v u (seq (get adj v))])
                     (conj visited v)
                     (assoc parent v u))))
          (recur (pop stack) visited parent))))))

(defn- cycle-edge-set
  [cyc]
  (let [k (count cyc)]
    (set (for [i (range k)]
           (hash-set (nth cyc i) (nth cyc (mod (inc i) k)))))))

(defn- compute-fragments
  "Computes all bridges (fragments) of embedded subgraph `(h-nodes, h-edges)`
   in 2-connected block `adj`."
  [adj h-nodes h-edges]
  ;; 1. Chord fragments: edges in adj \ h-edges with both endpoints in h-nodes
  (let [chords (loop [us   (seq h-nodes)
                      seen #{}
                      acc  []]
                 (if-let [u (first us)]
                   (let [[s' a']
                         (reduce (fn [[s a] v]
                                   (if (contains? h-nodes v)
                                     (let [ek (hash-set u v)]
                                       (if (or (contains? h-edges ek) (contains? s ek))
                                         [s a]
                                         [(conj s ek)
                                          (conj a {:type :chord :u u :v v :attachments #{u v}})]))
                                     [s a]))
                                 [seen acc]
                                 (get adj u))]
                     (recur (next us) s' a'))
                   acc))
        ;; 2. Component fragments: connected components of adj - h-nodes
        outside (remove h-nodes (keys adj))
        comps   (loop [rem outside
                       vis #{}
                       acc []]
                  (if-let [start (first rem)]
                    (if (contains? vis start)
                      (recur (next rem) vis acc)
                      (let [[knodes attach vis']
                            (loop [frontier (q/enqueue q/empty-queue start)
                                   kset     #{start}
                                   att      #{}
                                   vset     (conj vis start)]
                              (if-let [[u rest-q] (q/dequeue frontier)]
                                (let [[q' ks' at' vs']
                                      (reduce (fn [[qa ks at vs] nb]
                                                (cond
                                                  (contains? h-nodes nb)
                                                  [qa ks (conj at nb) vs]

                                                  (contains? vs nb)
                                                  [qa ks at vs]

                                                  :else
                                                  [(q/enqueue qa nb) (conj ks nb) at (conj vs nb)]))
                                              [rest-q kset att vset]
                                              (get adj u))]
                                  (recur q' ks' at' vs'))
                                [kset att vset]))]
                        (recur (next rem) vis' (conj acc {:type        :comp
                                                          :nodes       knodes
                                                          :attachments attach}))))
                    acc))]
    (into chords comps)))

(defn- find-fragment-path
  "Finds a simple path `[a ... b]` inside fragment `frag` connecting two
   distinct attachment vertices `a` and `b`."
  [adj frag]
  (if (= :chord (:type frag))
    [(:u frag) (:v frag)]
    (let [knodes (:nodes frag)
          attach (:attachments frag)
          a      (first attach)
          x0     (some (fn [nb] (when (contains? knodes nb) nb)) (get adj a))]
      ;; BFS through knodes from x0 until reaching a node adjacent to some b != a in attach
      (loop [frontier (q/enqueue q/empty-queue x0)
             parent   {x0 a}]
        (let [[u rest-q] (q/dequeue frontier)
              target-b   (some (fn [nb]
                                 (when (and (contains? attach nb) (not= nb a)) nb))
                               (get adj u))]
          (if (some? target-b)
            ;; Reconstruct path [a ... u target-b]
            (loop [curr u
                   rev  [target-b u]]
              (let [p (get parent curr)]
                (if (= p a)
                  (vec (rseq (conj rev a)))
                  (recur p (conj rev p)))))
            (let [[q' p']
                  (reduce (fn [[qa pa] nb]
                            (if (and (contains? knodes nb) (not (contains? pa nb)))
                              [(q/enqueue qa nb) (assoc pa nb u)]
                              [qa pa]))
                          [rest-q parent]
                          (get adj u))]
              (recur q' p'))))))))

(defn- face-arc
  "Returns inclusive slice along cyclic vector `face` from `idx-from` forward to `idx-to`."
  [face idx-from idx-to]
  (if (< idx-from idx-to)
    (subvec face idx-from (inc idx-to))
    (into (subvec face idx-from) (subvec face 0 (inc idx-to)))))

(defn- vec-index-of
  [v x]
  (let [n (count v)]
    (loop [i 0]
      (when (< i n)
        (if (= (nth v i) x)
          i
          (recur (inc i)))))))

(defn- split-face
  "Splits cyclic simple face `face` along path `path` (`[a ... b]`) into `[f1 f2]`."
  [face path]
  (let [a     (first path)
        b     (peek path)
        idx-a (vec-index-of face a)
        idx-b (vec-index-of face b)
        inner (subvec path 1 (dec (count path)))
        f1    (into (face-arc face idx-a idx-b) (rseq inner))
        f2    (into (face-arc face idx-b idx-a) inner)]
    [f1 f2]))

(defn- faces->embedding
  "Converts a complete planar face list of a 2-connected block into its
   combinatorial embedding `{u [nbr1 nbr2 ...]}`."
  [faces]
  (let [next-map
        (reduce (fn [m face]
                  (let [k (count face)]
                    (reduce (fn [acc i]
                              (let [a (nth face (mod (dec i) k))
                                    u (nth face i)
                                    b (nth face (mod (inc i) k))]
                                (assoc-in acc [u a] b)))
                            m
                            (range k))))
                {}
                faces)]
    (reduce-kv (fn [emb u transitions]
                 (let [start (first (keys transitions))
                       order (loop [curr start
                                    acc  []]
                               (let [acc' (conj acc curr)
                                     nxt  (get transitions curr)]
                                 (if (= nxt start)
                                   acc'
                                   (recur nxt acc'))))]
                   (assoc emb u order)))
               {}
               next-map)))

(defn- dmp-embed-block
  "Runs the exact DMP algorithm on a 2-connected block `edges`.
   Returns combinatorial embedding `{u [nbrs ...]}` or `nil` if non-planar."
  [edges]
  (if (= 1 (count edges))
    (let [[u v] (first edges)]
      {u [v] v [u]})
    (let [adj     (block-adj edges)
          n       (count adj)
          e-count (count edges)]
      ;; Fast necessary Euler condition for simple 2-connected graphs (n >= 3)
      (when (<= e-count (- (* 3 n) 6))
        (let [init-cyc  (find-initial-cycle adj)
              init-f0   init-cyc
              init-f1   (vec (rseq init-cyc))
              init-sets [(set init-f0) (set init-f1)]]
          (loop [h-nodes   (set init-cyc)
                 h-edges   (cycle-edge-set init-cyc)
                 faces     [init-f0 init-f1]
                 face-sets init-sets]
            (if (>= (count h-edges) e-count)
              (faces->embedding faces)
              (let [frags (compute-fragments adj h-nodes h-edges)
                    ;; Find fragment with minimum admissible face count
                    chosen
                    (reduce (fn [best frag]
                              (let [att (:attachments frag)
                                    adm (keep-indexed
                                         (fn [fi fset]
                                           (when (every? #(contains? fset %) att) fi))
                                         face-sets)
                                    cnt (count adm)]
                                (cond
                                  (zero? cnt)
                                  (reduced :nonplanar)

                                  (or (nil? best) (< cnt (:count best)))
                                  {:frag frag :face-idx (first adm) :count cnt}

                                  :else
                                  best)))
                            nil
                            frags)]
                (when (and (some? chosen) (not= :nonplanar chosen))
                  (let [{:keys [frag face-idx]} chosen
                        path      (find-fragment-path adj frag)
                        [f1 f2]   (split-face (nth faces face-idx) path)
                        faces'    (-> faces (assoc face-idx f1) (conj f2))
                        fsets'    (-> face-sets (assoc face-idx (set f1)) (conj (set f2)))
                        h-nodes'  (into h-nodes path)
                        h-edges'  (reduce (fn [es [x y]] (conj es (hash-set x y)))
                                          h-edges
                                          (partition 2 1 path))]
                    (recur h-nodes' h-edges' faces' fsets')))))))))))

;; =============================================================================
;; Public API: planar?, planar-embedding, embedding-faces, kuratowski-witness
;; =============================================================================

(defn planar-embedding
  "Computes an exact combinatorial planar embedding `{u [nbr1 nbr2 ...]}` for
   undirected graph `g` (mapping each vertex to its cyclic neighbor order), or
   returns `nil` if `g` is non-planar or directed.

   Self-loops are ignored for planarity. Every connected non-trivial component
   of the returned embedding satisfies Euler's formula `V - E + F = 2`.

   Time complexity: O(V^2). Space complexity: O(V + E)."
  [g]
  (when (model/undirected? g)
    (let [adj    (simple-adj g)
          n      (count adj)
          e      (quot (reduce + 0 (map count (vals adj))) 2)]
      (cond
        (zero? n) {}
        (and (>= n 3) (> e (- (* 3 n) 6))) nil
        :else
        (let [blocks (biconnected-blocks adj)
              init   (zipmap (keys adj) (repeat []))]
          (reduce (fn [emb blk]
                    (if-let [blk-emb (dmp-embed-block blk)]
                      ;; Glue block embedding into global embedding (concatenating at cut vertices)
                      (reduce-kv (fn [acc u nbrs]
                                   (update acc u into nbrs))
                                 emb
                                 blk-emb)
                      (reduced nil)))
                  init
                  blocks))))))

(defn planar?
  "Returns `true` if `g` is an undirected planar graph (exact test via
   biconnected decomposition + DMP face-splitting). Returns `false` for directed
   graphs.

   Time complexity: O(V^2). Space complexity: O(V + E)."
  [g]
  (if-not (model/undirected? g)
    false
    (let [adj (simple-adj g)
          n   (count adj)
          e   (quot (reduce + 0 (map count (vals adj))) 2)]
      (cond
        (<= n 4) true
        (> e (- (* 3 n) 6)) false
        (and (bipartite/bipartite? g) (> e (- (* 2 n) 4))) false
        :else (some? (planar-embedding g))))))

(defn embedding-faces
  "Traces all faces of a combinatorial planar embedding `{u [nbr1 nbr2 ...]}`
   returned by `planar-embedding`.

   Returns a vector of faces (each a vector of vertices in cyclic walk order).
   Isolated vertices (with empty neighbor lists) produce no half-edge faces."
  [embedding]
  (let [next-after (reduce-kv
                    (fn [m u nbrs]
                      (let [k (count nbrs)]
                        (if (zero? k)
                          m
                          (assoc m u
                                 (into {} (for [i (range k)]
                                            [(nth nbrs i) (nth nbrs (mod (inc i) k))]))))))
                    {}
                    embedding)
        all-darts  (for [[u nbrs] embedding
                         v        nbrs]
                     [u v])]
    (loop [darts   all-darts
           visited #{}
           faces   []]
      (if-let [[u0 v0 :as dart] (first darts)]
        (if (contains? visited dart)
          (recur (next darts) visited faces)
          (let [[face vis']
                (loop [u   u0
                       v   v0
                       vis visited
                       acc []]
                  (if (contains? vis [u v])
                    [acc vis]
                    (let [w (get-in next-after [v u])]
                      (recur v w (conj vis [u v]) (conj acc u)))))]
            (recur (next darts) vis' (conj faces face))))
        faces))))

;; =============================================================================
;; Kuratowski Witness Extraction (Minimal Non-Planar Subgraph -> K5 or K3,3)
;; =============================================================================

(defn- strip-self-loops
  [g]
  (reduce (fn [acc u]
            (if (model/has-edge? acc u u)
              (model/remove-edge acc u u)
              acc))
          g
          (keys (:nodes g))))

(defn- unique-undirected-edges
  [g]
  (loop [entries (seq (:out-edges g))
         seen    #{}
         acc     []]
    (if-let [[u nbrs] (first entries)]
      (let [[s' a'] (reduce (fn [[s a] v]
                              (let [k (hash-set u v)]
                                (if (or (= u v) (contains? s k))
                                  [s a]
                                  [(conj s k) (conj a [u v])])))
                            [seen acc]
                            (keys nbrs))]
        (recur (next entries) s' a'))
      acc)))

(defn- reduce-to-minimal-nonplanar
  [g]
  (let [clean   (strip-self-loops g)
        edges   (unique-undirected-edges clean)
        minimal (reduce (fn [acc [u v]]
                          (let [cand (model/remove-edge acc u v)]
                            (if (planar? cand) acc cand)))
                        clean
                        edges)]
    (reduce (fn [acc u]
              (if (zero? (model/out-degree acc u))
                (model/remove-node acc u)
                acc))
            minimal
            (keys (:nodes minimal)))))

(defn- smooth-degree-2
  "Homeomorphically contracts all degree-2 vertices in undirected graph `g`."
  [g]
  (loop [cur g]
    (if-let [u (some (fn [x] (when (= 2 (model/out-degree cur x)) x))
                     (keys (:nodes cur)))]
      (let [[v w] (vec (keys (get-in cur [:out-edges u])))]
        (recur (-> cur
                   (model/remove-node u)
                   (model/add-edge v w 1))))
      cur)))

(defn- identify-kuratowski-type
  [minimal]
  (let [core  (smooth-degree-2 minimal)
        nodes (keys (:nodes core))
        n     (count nodes)]
    (cond
      (and (= n 5) (every? #(= 4 (model/out-degree core %)) nodes))
      :k5

      (and (= n 6)
           (every? #(= 3 (model/out-degree core %)) nodes)
           (bipartite/bipartite? core))
      :k33

      :else
      :unknown)))

(defn kuratowski-witness
  "Extracts a Kuratowski witness (an edge-minimal subdivision of K5 or K3,3)
   proving that undirected graph `g` is non-planar.

   Returns `nil` if `g` is planar or directed, otherwise:
   `{:type :k5|:k33, :nodes [...], :edges [[u v] ...], :subgraph <Graph>}`.

   Time complexity: O(E * V^2)."
  [g]
  (when (and (model/undirected? g) (not (planar? g)))
    (let [minimal (reduce-to-minimal-nonplanar g)
          ktype   (identify-kuratowski-type minimal)]
      {:type     ktype
       :nodes    (vec (keys (:nodes minimal)))
       :edges    (unique-undirected-edges minimal)
       :subgraph minimal})))

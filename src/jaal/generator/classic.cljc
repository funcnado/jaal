(ns jaal.generator.classic
  "Deterministic generators for classic graph families, trees, ladders, Platonic
   solids, and famous named graphs.

   Every generator defaults to `:undirected` and accepts an optional `opts` map
   with `{:kind :directed}` (or `:undirected`)."
  (:require [jaal.model :as model]))

(defn- init-nodes
  [n opts]
  (let [kind (get opts :kind :undirected)]
    (reduce (fn [g i] (model/add-node g i)) (model/new-graph kind) (range n))))

(defn- build-graph
  [n edges opts]
  (if (<= n 0)
    (model/new-graph (get opts :kind :undirected))
    (reduce (fn [g [u v]] (model/add-edge g u v 1))
            (init-nodes n opts)
            edges)))

;; =============================================================================
;; Basic Families
;; =============================================================================

(defn empty-graph
  "Generates an edgeless graph on `n` vertices `0..n-1`."
  ([n] (empty-graph n {}))
  ([n opts] (build-graph n [] opts)))

(defn complete
  "Generates the complete graph K_n on `n` vertices."
  ([n] (complete n {}))
  ([n opts]
   (if (<= n 0)
     (model/new-graph (get opts :kind :undirected))
     (let [dir?  (= :directed (get opts :kind :undirected))
           edges (if dir?
                   (for [i (range n) j (range n) :when (not= i j)] [i j])
                   (for [i (range n) j (range (inc i) n)] [i j]))]
       (build-graph n edges opts)))))

(defn path
  "Generates the path graph P_n on `n` vertices (`0 - 1 - ... - (n-1)`)."
  ([n] (path n {}))
  ([n opts]
   (build-graph n (for [i (range (dec n))] [i (inc i)]) opts)))

(defn cycle-graph
  "Generates the cycle graph C_n on `n` vertices (`n >= 3`; empty if `< 3`)."
  ([n] (cycle-graph n {}))
  ([n opts]
   (if (< n 3)
     (model/new-graph (get opts :kind :undirected))
     (build-graph n (for [i (range n)] [i (mod (inc i) n)]) opts))))

(defn star
  "Generates the star graph S_n on `n` vertices (center `0`, leaves `1..n-1`)."
  ([n] (star n {}))
  ([n opts]
   (build-graph n (for [i (range 1 n)] [0 i]) opts)))

(defn wheel
  "Generates the wheel graph W_n on `n` vertices (`n >= 4`: hub `0` connected to
   rim cycle `1..n-1`; empty if `n < 4`)."
  ([n] (wheel n {}))
  ([n opts]
   (if (< n 4)
     (model/new-graph (get opts :kind :undirected))
     (let [rim    (for [i (range 1 n)] [i (if (= i (dec n)) 1 (inc i))])
           spokes (for [i (range 1 n)] [0 i])]
       (build-graph n (concat rim spokes) opts)))))

(defn complete-bipartite
  "Generates the complete bipartite graph K_{m,n} on `m + n` vertices
   (left `0..m-1`, right `m..m+n-1`)."
  ([m n] (complete-bipartite m n {}))
  ([m n opts]
   (if (or (neg? m) (neg? n))
     (model/new-graph (get opts :kind :undirected))
     (let [edges (for [i (range m) j (range m (+ m n))] [i j])]
       (build-graph (+ m n) edges opts)))))

(defn grid-2d
  "Generates an undirected/directed `rows x cols` 2D grid graph with nodes
   indexed `r * cols + c`."
  ([rows cols] (grid-2d rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (model/new-graph (get opts :kind :undirected))
     (let [idx   (fn [r c] (+ (* r cols) c))
           edges (concat
                  (for [r (range rows) c (range (dec cols))]
                    [(idx r c) (idx r (inc c))])
                  (for [r (range (dec rows)) c (range cols)]
                    [(idx r c) (idx (inc r) c)]))]
       (build-graph (* rows cols) edges opts)))))

;; =============================================================================
;; Trees
;; =============================================================================

(defn kary-tree
  "Generates a complete k-ary tree of given `depth` (depth 0 = single root node).
   `opts`: `:arity` (default `2`), `:kind` (default `:undirected`)."
  ([depth] (kary-tree depth {}))
  ([depth opts]
   (let [k (get opts :arity 2)]
     (cond
       (or (neg? depth) (< k 1))
       (model/new-graph (get opts :kind :undirected))

       (zero? depth)
       (build-graph 1 [] opts)

       (= k 1)
       (path (inc depth) opts)

       :else
       (let [n     (loop [d 0 p 1 total 0]
                     (if (> d depth)
                       total
                       (recur (inc d) (* p k) (+ total p))))
             edges (for [i (range 1 n)] [(quot (dec i) k) i])]
         (build-graph n edges opts))))))

(defn binary-tree
  "Generates a complete binary tree of given `depth` (`2^(depth+1) - 1` nodes)."
  ([depth] (binary-tree depth {}))
  ([depth opts] (kary-tree depth (assoc opts :arity 2))))

(defn complete-kary
  "Generates a complete k-ary tree on exactly `n` vertices (`0..n-1`), filled
   level-by-level. `opts`: `:arity` (default `2`), `:kind`."
  ([n] (complete-kary n {}))
  ([n opts]
   (let [k (get opts :arity 2)]
     (if (or (<= n 0) (< k 1))
       (model/new-graph (get opts :kind :undirected))
       (build-graph n (for [i (range 1 n)] [(quot (dec i) k) i]) opts)))))

(defn caterpillar
  "Generates a caterpillar tree on `n` vertices with a central spine of length
   `:spine-length` (defaults to `(max 1 (quot n 2))`), attaching the remaining
   vertices as leaves along the spine."
  ([n] (caterpillar n {}))
  ([n opts]
   (if (<= n 0)
     (model/new-graph (get opts :kind :undirected))
     (let [spine  (min n (max 1 (get opts :spine-length (max 1 (quot n 2)))))
           s-edge (for [i (range (dec spine))] [i (inc i)])
           leaves (for [i (range spine n)] [(mod (- i spine) spine) i])]
       (build-graph n (concat s-edge leaves) opts)))))

;; =============================================================================
;; Hypercube, Ladders & Algebraic Families
;; =============================================================================

(defn hypercube
  "Generates the `d`-dimensional hypercube Q_d (`2^d` vertices, `d * 2^(d-1)` edges)."
  ([d] (hypercube d {}))
  ([d opts]
   (if (neg? d)
     (model/new-graph (get opts :kind :undirected))
     (let [n     (bit-shift-left 1 d)
           edges (for [u (range n)
                       b (range d)
                       :let [v (bit-xor u (bit-shift-left 1 b))]
                       :when (< u v)]
                   [u v])]
       (build-graph n edges opts)))))

(defn ladder
  "Generates the ladder graph L_n = P_n x K_2 (`2n` vertices, `3n - 2` edges)."
  ([n] (ladder n {}))
  ([n opts]
   (if (<= n 0)
     (model/new-graph (get opts :kind :undirected))
     (let [top   (for [i (range (dec n))] [i (inc i)])
           bot   (for [i (range (dec n))] [(+ n i) (+ n i 1)])
           rungs (for [i (range n)] [i (+ n i)])]
       (build-graph (* 2 n) (concat top bot rungs) opts)))))

(defn circular-ladder
  "Generates the circular ladder (prism) graph CL_n = C_n x K_2 (`2n` vertices,
   `3n` edges, `n >= 3`)."
  ([n] (circular-ladder n {}))
  ([n opts]
   (if (< n 3)
     (model/new-graph (get opts :kind :undirected))
     (let [top   (for [i (range n)] [i (mod (inc i) n)])
           bot   (for [i (range n)] [(+ n i) (+ n (mod (inc i) n))])
           rungs (for [i (range n)] [i (+ n i)])]
       (build-graph (* 2 n) (concat top bot rungs) opts)))))

(def ^{:arglists '([n] [n opts])} prism
  "Alias for `circular-ladder`."
  circular-ladder)

(defn mobius-ladder
  "Generates the Mobius ladder M_n on `2n` vertices (`n >= 2`: cycle of length
   `2n` plus opposite rungs `i -- i+n`)."
  ([n] (mobius-ladder n {}))
  ([n opts]
   (if (< n 2)
     (model/new-graph (get opts :kind :undirected))
     (let [m     (* 2 n)
           rim   (for [i (range m)] [i (mod (inc i) m)])
           rungs (for [i (range n)] [i (+ i n)])]
       (build-graph m (concat rim rungs) opts)))))

(defn friendship
  "Generates the friendship (Dutch windmill) graph F_n: `n` triangles sharing
   vertex `0` (`2n + 1` vertices, `3n` edges)."
  ([n] (friendship n {}))
  ([n opts]
   (if (< n 1)
     (model/new-graph (get opts :kind :undirected))
     (let [edges (for [i (range n)
                       :let [a (inc (* 2 i))
                             b (+ 2 (* 2 i))]
                       e [[0 a] [0 b] [a b]]]
                   e)]
       (build-graph (inc (* 2 n)) edges opts)))))

(defn windmill
  "Generates the windmill graph Wd(k, n): `n` copies of K_k sharing vertex `0`
   (`n * (k - 1) + 1` vertices; requires `k >= 2, n >= 1`)."
  ([k n] (windmill k n {}))
  ([k n opts]
   (if (or (< k 2) (< n 1))
     (model/new-graph (get opts :kind :undirected))
     (let [total (inc (* n (dec k)))
           edges (for [c (range n)
                       :let [base  (inc (* c (dec k)))
                             verts (into [0] (range base (+ base (dec k))))]
                       i (range k)
                       j (range (inc i) k)]
                   [(nth verts i) (nth verts j)])]
       (build-graph total edges opts)))))

(defn book
  "Generates the book graph B_n: `n` 4-cycles (pages) sharing a common spine
   edge `0 -- 1` (`2n + 2` vertices, `3n + 1` edges)."
  ([n] (book n {}))
  ([n opts]
   (if (< n 1)
     (model/new-graph (get opts :kind :undirected))
     (let [pages (for [i (range n)
                       :let [a (+ 2 (* 2 i))
                             b (+ 3 (* 2 i))]
                       e [[0 a] [a b] [b 1]]]
                   e)]
       (build-graph (+ 2 (* 2 n)) (cons [0 1] pages) opts)))))

(defn crown
  "Generates the crown graph S_n^0 = K_{n,n} minus a perfect matching (`2n`
   vertices, `n(n - 1)` edges, `n >= 2`)."
  ([n] (crown n {}))
  ([n opts]
   (if (< n 2)
     (model/new-graph (get opts :kind :undirected))
     (let [edges (for [i (range n)
                       j (range n)
                       :when (not= i j)]
                   [i (+ n j)])]
       (build-graph (* 2 n) edges opts)))))

(defn turan
  "Generates the Turan graph T(n, r): complete `r`-partite graph on `n` vertices
   with partition sizes differing by at most 1 (`n >= 1, r >= 1`)."
  ([n r] (turan n r {}))
  ([n r opts]
   (if (or (<= n 0) (<= r 0))
     (model/new-graph (get opts :kind :undirected))
     (let [r'    (min n r)
           part  (fn [u] (mod u r'))
           edges (for [u (range n)
                       v (range (inc u) n)
                       :when (not= (part u) (part v))]
                   [u v])]
       (build-graph n edges opts)))))

(defn lollipop
  "Generates the lollipop graph L_{m,n}: a clique K_m (`0..m-1`) connected to
   a path P_n (`m..m+n-1`) via `(m-1) -- m` (`m >= 1, n >= 0`)."
  ([m n] (lollipop m n {}))
  ([m n opts]
   (if (or (< m 1) (neg? n))
     (model/new-graph (get opts :kind :undirected))
     (let [clique (for [i (range m) j (range (inc i) m)] [i j])
           bridge (when (pos? n) [[(dec m) m]])
           tail   (for [i (range m (+ m n -1))] [i (inc i)])]
       (build-graph (+ m n) (concat clique bridge tail) opts)))))

(defn barbell
  "Generates the barbell graph: two cliques of size `m1` connected by a path
   of `m2` intermediate vertices (`2*m1 + m2` vertices; `m1 >= 1, m2 >= 0`)."
  ([m1 m2] (barbell m1 m2 {}))
  ([m1 m2 opts]
   (if (or (< m1 1) (neg? m2))
     (model/new-graph (get opts :kind :undirected))
     (let [total   (+ (* 2 m1) m2)
           c1      (for [i (range m1) j (range (inc i) m1)] [i j])
           c2-off  (+ m1 m2)
           c2      (for [i (range m1) j (range (inc i) m1)] [(+ c2-off i) (+ c2-off j)])
           path-es (if (zero? m2)
                     [[(dec m1) c2-off]]
                     (concat [[(dec m1) m1]]
                             (for [i (range m1 (+ m1 m2 -1))] [i (inc i)])
                             [[(+ m1 m2 -1) c2-off]]))]
       (build-graph total (concat c1 c2 path-es) opts)))))

;; =============================================================================
;; Platonic Solids & Famous Named Graphs
;; =============================================================================

(defn tetrahedron
  "Generates the tetrahedron graph (K_4: 4 vertices, 6 edges, 3-regular)."
  ([] (tetrahedron {}))
  ([opts] (complete 4 opts)))

(defn cube
  "Generates the cube graph (Q_3: 8 vertices, 12 edges, 3-regular, 6 faces)."
  ([] (cube {}))
  ([opts] (hypercube 3 opts)))

(defn octahedron
  "Generates the octahedron graph (6 vertices, 12 edges, 4-regular, 8 faces)."
  ([] (octahedron {}))
  ([opts]
   (build-graph 6
                [[0 1] [0 2] [0 3] [0 4]
                 [5 1] [5 2] [5 3] [5 4]
                 [1 2] [2 3] [3 4] [4 1]]
                opts)))

(defn dodecahedron
  "Generates the dodecahedron graph (20 vertices, 30 edges, 3-regular, planar
   with 12 pentagonal faces, girth 5)."
  ([] (dodecahedron {}))
  ([opts]
   (let [outer (for [i (range 5)] [i (mod (inc i) 5)])
         inner (for [i (range 5)] [(+ 15 i) (+ 15 (mod (inc i) 5))])
         mid   (for [i (range 10)] [(+ 5 i) (+ 5 (mod (inc i) 10))])
         o->m  (for [i (range 5)] [i (+ 5 (* 2 i))])
         i->m  (for [i (range 5)] [(+ 15 i) (+ 6 (* 2 i))])]
     (build-graph 20 (concat outer inner mid o->m i->m) opts))))

(defn icosahedron
  "Generates the icosahedron graph (12 vertices, 30 edges, 5-regular, planar
   with 20 triangular faces)."
  ([] (icosahedron {}))
  ([opts]
   (build-graph 12
                [[0 1] [0 2] [0 3] [0 4] [0 5]
                 [1 2] [2 3] [3 4] [4 5] [5 1]
                 [1 6] [2 6] [2 7] [3 7] [3 8]
                 [4 8] [4 9] [5 9] [5 10] [1 10]
                 [6 7] [7 8] [8 9] [9 10] [10 6]
                 [11 6] [11 7] [11 8] [11 9] [11 10]]
                opts)))

(defn petersen
  "Generates the Petersen graph (10 vertices, 15 edges, 3-regular, non-planar)."
  ([] (petersen {}))
  ([opts]
   (build-graph 10
                [[0 1] [1 2] [2 3] [3 4] [4 0]
                 [5 7] [7 9] [9 6] [6 8] [8 5]
                 [0 5] [1 6] [2 7] [3 8] [4 9]]
                opts)))

(defn sedgewick-maze
  "Generates Sedgewick's classic 8-node, 10-edge maze example graph."
  ([] (sedgewick-maze {}))
  ([opts]
   (build-graph 8
                [[0 2] [0 7] [0 5] [1 7] [2 6]
                 [3 4] [3 5] [4 5] [4 7] [4 6]]
                opts)))

(def ^:private tutte-adj
  [[1 2 3] [4 26] [10 11] [18 19] [5 33] [6 29] [7 27] [8 14]
   [9 38] [10 37] [39] [12 39] [13 35] [14 15] [34] [16 22]
   [17 44] [18 43] [45] [20 45] [21 41] [22 23] [40] [24 27]
   [25 32] [26 31] [33] [28] [29 32] [30] [31 33] [32]
   [] [] [35 38] [36] [37 39] [38] [] []
   [41 44] [42] [43 45] [44] [] []])

(defn tutte
  "Generates the Tutte graph (46 vertices, 69 edges, 3-regular, planar,
   non-Hamiltonian)."
  ([] (tutte {}))
  ([opts]
   (let [edges (for [[u nbrs] (map-indexed vector tutte-adj)
                     v        nbrs]
                 [u v])]
     (build-graph 46 edges opts))))

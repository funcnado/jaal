(ns jaal.pbt.property-pbt-test
  "Property-based tests for jaal.property: Bipartite, Cyclicity, Eulerian,
   Cliques, Structure & Chordality (vs brute-force induced-cycle oracle),
   Coloring, Tree Decomposition, Exact Planarity (dual Euler-formula +
   Kuratowski certificate!), and Weisfeiler-Lehman hashing."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop-check]
               :cljs [clojure.test.check.properties :as prop-check :include-macros true])
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]
            [jaal.property :as prop]
            [jaal.transform :as tx]))

;; =============================================================================
;; Helpers & Oracles
;; =============================================================================

(defn- gen-loopless-undirected
  [max-n max-e]
  (gen/let [n  (gen/choose 0 max-n)
            e  (gen/choose 0 max-e)
            gr (g/gen-graph-custom :undirected n e (gen/return 1))]
    (tx/remove-self-loops gr)))

(defn- has-induced-cycle-ge-4?
  "Exact brute-force oracle: returns true iff loopless undirected graph `g`
   contains a chordless cycle of length >= 4."
  [g]
  (let [nodes (vec (keys (:nodes g)))
        adj   (reduce-kv (fn [m u _]
                           (assoc m u (disj (set (keys (get-in g [:out-edges u]))) u)))
                         {}
                         (:nodes g))]
    (letfn [(dfs [start curr path-vec]
              (let [len (count path-vec)]
                (some (fn [nxt]
                        (when-not (some #(= % nxt) path-vec)
                          ;; nxt must not have chords to any internal vertex path-vec[1 .. len-2]
                          (when (not-any? #(contains? (get adj nxt) %)
                                          (when (> len 2) (subvec path-vec 1 (dec len))))
                            (cond
                              (= len 1)
                              (dfs start nxt (conj path-vec nxt))

                              (contains? (get adj nxt) start)
                              ;; Adjacent to start: closes a chordless cycle of length len + 1!
                              (>= len 3)

                              :else
                              (dfs start nxt (conj path-vec nxt))))))
                      (get adj curr))))]
      (boolean (some (fn [s] (dfs s s [s])) nodes)))))

(defn- edge-multiset
  "Canonical edge multiset `{edge-key count}` for verifying Eulerian walks."
  [g]
  (if (jaal/undirected? g)
    (loop [entries (seq (:out-edges g))
           seen    #{}
           acc     {}]
      (if-let [[u nbrs] (first entries)]
        (let [[s' a'] (reduce (fn [[s a] v]
                                (let [k (hash-set u v)]
                                  (if (contains? s k)
                                    [s a]
                                    [(conj s k) (update a k (fnil inc 0))])))
                              [seen acc]
                              (keys nbrs))]
          (recur (next entries) s' a'))
        acc))
    (reduce-kv (fn [acc u nbrs]
                 (reduce (fn [a v] (update a [u v] (fnil inc 0)))
                         acc
                         (keys nbrs)))
               {}
               (:out-edges g))))

(defn- walk-edge-multiset
  [undir? walk]
  (reduce (fn [acc [u v]]
            (let [k (if undir? (hash-set u v) [u v])]
              (update acc k (fnil inc 0))))
          {}
          (partition 2 1 walk)))

(defn- smooth-deg2
  [g]
  (loop [cur g]
    (if-let [u (some (fn [x] (when (= 2 (jaal/out-degree cur x)) x))
                     (jaal/nodes cur))]
      (let [[v w] (vec (jaal/neighbor-ids cur u))]
        (recur (-> cur (jaal/remove-node u) (jaal/add-edge v w 1))))
      cur)))

;; =============================================================================
;; Bipartite, Cyclicity & Structure Properties
;; =============================================================================

(defspec bipartite-partition-and-coloring-laws 100
  (prop-check/for-all [gr g/gen-graph]
    (let [bip? (prop/bipartite? gr)
          part (prop/partition gr)
          cols (prop/two-coloring gr)]
      (if-not bip?
        (and (nil? part) (nil? cols))
        (let [{:keys [left right]} part]
          (and (some? part)
               (some? cols)
               (= (set (jaal/nodes gr)) (into left right))
               (empty? (filter right left))
               (prop/valid-coloring? gr cols)
               (every? (fn [[u nbrs]]
                         (every? (fn [v]
                                   (or (and (contains? left u) (contains? right v))
                                       (and (contains? right u) (contains? left v))))
                                 (keys nbrs)))
                       (:out-edges gr))))))))

(defspec cyclicity-tree-forest-branching-laws 100
  (prop-check/for-all [gr g/gen-graph]
    (and (= (prop/acyclic? gr) (not (prop/cyclic? gr)))
         (= (prop/forest? gr) (and (jaal/undirected? gr) (prop/acyclic? gr)))
         (= (prop/tree? gr)
            (and (prop/forest? gr) (pos? (jaal/order gr)) (prop/connected? gr)))
         (= (prop/branching? gr)
            (and (jaal/directed? gr)
                 (prop/acyclic? gr)
                 (every? #(<= (jaal/in-degree gr %) 1) (jaal/nodes gr)))))))

(defn- canonical-cycle
  "Rotates a cycle vector so its smallest element comes first."
  [c]
  (let [n   (count c)
        idx (loop [i 1 best 0]
              (if (< i n)
                (if (neg? (compare (nth c i) (nth c best)))
                  (recur (inc i) i)
                  (recur (inc i) best))
                best))]
    (into (subvec c idx) (subvec c 0 idx))))

(defn- valid-directed-simple-cycle?
  [g c]
  (and (vector? c)
       (pos? (count c))
       (= (count c) (count (set c)))
       (let [k (count c)]
         (every? (fn [i]
                   (jaal/has-edge? g (nth c i) (nth c (mod (inc i) k))))
                 (range k)))))

(defspec simple-cycles-validity-uniqueness-and-cyclicity-agreement 60
  (prop-check/for-all [[gr cap] (gen/let [n   (gen/choose 0 6)
                                          e   (gen/choose 0 14)
                                          gr  (g/gen-graph-custom :directed n e (gen/return 1))
                                          cap (gen/choose 0 6)]
                                  [gr cap])]
    (let [cs     (prop/simple-cycles gr)
          cs-cap (prop/simple-cycles gr {:max-cycles cap})
          canon  (mapv canonical-cycle cs)
          g-len  (prop/girth gr)]
      (and (= (empty? cs) (prop/acyclic? gr))
           (every? #(valid-directed-simple-cycle? gr %) cs)
           (= (count canon) (count (set canon)))
           (= (count cs-cap) (min cap (count cs)))
           (every? #(valid-directed-simple-cycle? gr %) cs-cap)
           (= g-len (when (seq cs) (reduce min (map count cs))))))))

(defspec cycle-basis-rank-and-undirected-girth-laws 80
  (prop-check/for-all [gr (gen-loopless-undirected 10 22)]
    (let [basis (prop/cycle-basis gr)
          v     (jaal/order gr)
          e     (jaal/edge-count gr)
          c     (count (conn/connected-components gr))
          g-len (prop/girth gr)]
      (and (= (count basis) (+ (- e v) c))
           (every? (fn [cyc]
                     (and (>= (count cyc) 3)
                          (valid-directed-simple-cycle? gr cyc)))
                   basis)
           (if (prop/acyclic? gr)
             (and (empty? basis) (nil? g-len))
             (and (seq basis)
                  (some? g-len)
                  (>= g-len 3)
                  (<= g-len (reduce min (map count basis)))))))))

;; =============================================================================
;; Eulerian Properties
;; =============================================================================

(defspec eulerian-walk-traverses-every-edge-exactly-once 100
  (prop-check/for-all [gr (gen/let [kind g/gen-graph-type
                                    n    (gen/choose 1 7)
                                    e    (gen/choose 0 14)]
                            (g/gen-graph-custom kind n e (gen/return 1)))]
    (let [undir?  (jaal/undirected? gr)
          orig-ms (edge-multiset gr)
          has-c?  (prop/has-eulerian-circuit? gr)
          has-p?  (prop/has-eulerian-path? gr)
          circ    (prop/eulerian-circuit gr)
          path    (prop/eulerian-path gr)]
      (and (if has-c? has-p? true)
           (if has-c?
             (and (some? circ)
                  (= (first circ) (peek circ))
                  (= orig-ms (walk-edge-multiset undir? circ)))
             (nil? circ))
           (if has-p?
             (and (some? path)
                  (= orig-ms (walk-edge-multiset undir? path)))
             (nil? path))))))

;; =============================================================================
;; Cliques & Chordality Properties
;; =============================================================================

(defspec bron-kerbosch-cliques-valid-and-maximal 80
  (prop-check/for-all [gr (gen-loopless-undirected 9 20)]
    (let [cliques (prop/all-maximal-cliques gr)
          max-c   (prop/max-clique gr)
          nodes   (jaal/nodes gr)]
      (and
       ;; Every clique is complete and cannot be extended by any other node
       (every? (fn [c]
                 (and (every? (fn [u]
                                (every? (fn [v] (or (= u v) (jaal/has-edge? gr u v))) c))
                              c)
                      (not-any? (fn [w]
                                  (and (not (contains? c w))
                                       (every? #(jaal/has-edge? gr w %) c)))
                                nodes)))
               cliques)
       ;; max-clique has maximum size among all maximal cliques
       (if (empty? cliques)
         (empty? max-c)
         (= (count max-c) (reduce max (map count cliques))))
       ;; k-cliques of size 2 equals edge-count
       (= (jaal/edge-count gr) (count (prop/k-cliques gr 2)))))))

(defspec chordal-matches-exact-induced-cycle-oracle-and-valid-peo 80
  (prop-check/for-all [gr (gen-loopless-undirected 7 15)]
    (let [ch?    (prop/chordal? gr)
          peo    (prop/perfect-elimination-ordering gr)
          cc     (prop/chordal-coloring gr)
          cq     (prop/chordal-max-clique gr)
          ci     (prop/chordal-max-independent-set gr)
          oracle (not (has-induced-cycle-ge-4? gr))]
      (and (= ch? oracle)
           (if-not ch?
             (and (nil? peo) (nil? cc) (nil? cq) (nil? ci))
             (let [pos   (zipmap peo (range))
                   omega (count (prop/max-clique gr))
                   alpha (count (prop/max-clique (tx/complement gr)))]
               (and (= (set peo) (set (jaal/nodes gr)))
                    ;; Every vertex's later neighbors in PEO form a clique
                    (every? (fn [v]
                              (let [pv    (get pos v)
                                    later (filter #(> (get pos %) pv) (jaal/neighbor-ids gr v))]
                                (every? (fn [a]
                                          (every? (fn [b] (or (= a b) (jaal/has-edge? gr a b)))
                                                  later))
                                        later)))
                            peo)
                    ;; Exact chordal coloring, max clique, and max independent set
                    (prop/valid-coloring? gr (:colors cc))
                    (= (:chromatic-number cc) omega)
                    (= (count cq) omega)
                    (every? (fn [a]
                              (every? (fn [b] (or (= a b) (jaal/has-edge? gr a b))) cq))
                            cq)
                    (= (count ci) alpha)
                    (every? (fn [a]
                              (every? (fn [b] (or (= a b) (not (jaal/has-edge? gr a b)))) ci))
                            ci))))))))

;; =============================================================================
;; Coloring Properties
;; =============================================================================

(defspec coloring-omega-le-exact-le-heuristics 80
  (prop-check/for-all [gr (gen-loopless-undirected 8 18)]
    (let [omega  (count (prop/max-clique gr))
          greedy (prop/coloring-greedy gr)
          sdl    (prop/coloring-sdl gr)
          dsatur (prop/coloring-dsatur gr)
          exact  (prop/coloring-exact gr)]
      (and (prop/valid-coloring? gr (:colors greedy))
           (prop/valid-coloring? gr (:colors sdl))
           (prop/valid-coloring? gr (:colors dsatur))
           (prop/valid-coloring? gr (:colors exact))
           (false? (:timed-out? exact))
           (<= omega (:chromatic-number exact))
           (<= (:chromatic-number exact) (:chromatic-number dsatur))
           (<= (:chromatic-number exact) (:chromatic-number sdl))
           (<= (:chromatic-number exact) (:chromatic-number greedy))
           ;; Bipartite iff chromatic number <= 2
           (= (prop/bipartite? gr) (<= (:chromatic-number exact) 2))))))

;; =============================================================================
;; Tree Decomposition Properties
;; =============================================================================

(defspec tree-decomposition-always-valid-for-both-heuristics 80
  (prop-check/for-all [gr g/gen-graph]
    (let [td-deg  (prop/tree-decomposition gr {:heuristic :min-degree})
          td-fill (prop/tree-decomposition gr {:heuristic :min-fill})]
      (and (prop/valid-tree-decomposition? td-deg gr)
           (prop/valid-tree-decomposition? td-fill gr)
           (<= (:width td-deg) (max 0 (dec (jaal/order gr))))
           (<= (:width td-fill) (max 0 (dec (jaal/order gr))))))))

(defspec tree-decomposition-width-is-1-on-trees 50
  (prop-check/for-all [tr g/gen-tree]
    (and (= 1 (prop/treewidth-upper-bound tr {:heuristic :min-degree}))
         (= 1 (prop/treewidth-upper-bound tr {:heuristic :min-fill})))))

;; =============================================================================
;; Planarity Dual Certificate: Euler Formula Embedding OR Kuratowski K5 / K3,3
;; =============================================================================

(defspec planarity-exact-dual-certificate 100
  (prop-check/for-all [gr (gen-loopless-undirected 9 24)]
    (if (prop/planar? gr)
      (let [emb    (prop/planar-embedding gr)
            faces  (prop/embedding-faces emb)
            ;; Verify Euler's formula V_noniso - E + F = 2 * C_noniso
            comps  (conn/connected-components gr)
            noniso (filter #(> (count %) 1) comps)
            v-ni   (reduce + 0 (map count noniso))
            e-ni   (jaal/edge-count gr)
            c-ni   (count noniso)]
        (and (some? emb)
             (nil? (prop/kuratowski-witness gr))
             ;; Rotation system contains exact loopless neighbor set at every vertex
             (every? (fn [u]
                       (let [ord (get emb u)
                             ns  (set (jaal/neighbor-ids gr u))]
                         (and (= (count ord) (count ns))
                              (= (set ord) ns))))
                     (jaal/nodes gr))
             ;; Exact Euler's Formula for planar combinatorial embeddings!
             (= (+ (- v-ni e-ni) (count faces))
                (* 2 c-ni))))
      ;; Non-planar: must yield a genuine K5 or K3,3 subdivision witness!
      (let [w (prop/kuratowski-witness gr)]
        (and (nil? (prop/planar-embedding gr))
             (some? w)
             (contains? #{:k5 :k33} (:type w))
             ;; Witness subgraph edges all exist in original graph
             (every? (fn [[u v]] (jaal/has-edge? gr u v)) (:edges w))
             ;; Smoothed core is literally K5 or K3,3
             (let [core (smooth-deg2 (:subgraph w))]
               (if (= :k5 (:type w))
                 (and (= 5 (jaal/order core)) (= 10 (jaal/edge-count core)))
                 (and (= 6 (jaal/order core))
                      (= 9 (jaal/edge-count core))
                      (prop/bipartite? core)))))))))

;; =============================================================================
;; Weisfeiler-Lehman Invariance under Isomorphic Relabeling
;; =============================================================================

(defspec wl-hash-invariant-under-random-relabeling 80
  (prop-check/for-all [gr   g/gen-graph
                       seed (gen/choose 1 10000)]
    (let [nodes (vec (jaal/nodes gr))
          ;; Deterministic bijection via affine/keyword relabeling
          rmap  (zipmap nodes (map #(keyword (str "v" (+ seed (* % 37)))) (range (count nodes))))
          gr2   (tx/relabel-nodes gr rmap)]
      (and (= 32 (count (prop/graph-hash gr)))
           (= (prop/graph-hash gr) (prop/graph-hash gr2))
           (prop/wl-isomorphic? gr gr2)))))

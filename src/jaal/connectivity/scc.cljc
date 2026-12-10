(ns jaal.connectivity.scc
  "Strongly Connected Components (SCC) algorithms for directed graphs.

   Both Tarjan's (single-pass) and Kosaraju's (two-pass using O(1) `transpose`)
   are implemented iteratively for O(V + E) time and stack safety on deep graphs."
  (:require [jaal.csr :as csr]
            [jaal.dag :as dag]
            [jaal.model :as model]))

(defn- csr-tarjan
  "Iterative primitive-array Tarjan SCC over a `CSRGraph`. O(V + E)."
  [g]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^ints idx-arr :cljs idx-arr) (csr/make-ints n)
        #?(:clj ^ints low-arr :cljs low-arr) (csr/make-ints n)
        #?(:clj ^bytes on-stk :cljs on-stk)  (csr/make-bytes n)
        #?(:clj ^ints t-stk :cljs t-stk)     (csr/make-ints n)
        #?(:clj ^ints v-stk :cljs v-stk)     (csr/make-ints n)
        #?(:clj ^ints k-stk :cljs k-stk)     (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (aset idx-arr i (int -1))
        (recur (inc i))))
    (loop [start 0
           timer 0
           sccs  (transient [])]
      (if (< start n)
        (if (not= (aget idx-arr start) -1)
          (recur (inc start) timer sccs)
          (do
            (aset idx-arr start (int timer))
            (aset low-arr start (int timer))
            (aset on-stk start (byte 1))
            (aset t-stk 0 (int start))
            (aset v-stk 0 (int start))
            (aset k-stk 0 (aget out-off start))
            (let [[tm' sccs']
                  (loop [sp  0
                         tsp 1
                         tm  (inc timer)
                         out sccs]
                    (if (>= sp 0)
                      (let [u  (aget v-stk sp)
                            k  (aget k-stk sp)
                            hi (aget out-off (inc u))]
                        (if (< k hi)
                          (let [v (aget out-tgt k)]
                            (aset k-stk sp (int (inc k)))
                            (cond
                              (= (aget idx-arr v) -1)
                              (do
                                (aset idx-arr v (int tm))
                                (aset low-arr v (int tm))
                                (aset on-stk v (byte 1))
                                (aset t-stk tsp v)
                                (let [sp' (inc sp)]
                                  (aset v-stk sp' v)
                                  (aset k-stk sp' (aget out-off v))
                                  (recur sp' (inc tsp) (inc tm) out)))

                              (not= (aget on-stk v) 0)
                              (let [lu (aget low-arr u)
                                    iv (aget idx-arr v)]
                                (when (< iv lu)
                                  (aset low-arr u iv))
                                (recur sp tsp tm out))

                              :else
                              (recur sp tsp tm out)))
                          ;; Finished vertex u
                          (let [sp' (dec sp)
                                lu  (aget low-arr u)]
                            (when (>= sp' 0)
                              (let [p  (aget v-stk sp')
                                    lp (aget low-arr p)]
                                (when (< lu lp)
                                  (aset low-arr p lu))))
                            (if (= lu (aget idx-arr u))
                              (let [[tsp' comp]
                                    (loop [tp (dec tsp) c (transient [])]
                                      (let [w  (aget t-stk tp)
                                            id (if (some? ns) (nth ns w) w)
                                            c' (conj! c id)]
                                        (aset on-stk w (byte 0))
                                        (if (= w u)
                                          [tp (persistent! c')]
                                          (recur (dec tp) c'))))]
                                (recur sp' (long tsp') tm (conj! out comp)))
                              (recur sp' tsp tm out)))))
                      [tm out]))]
              (recur (inc start) (long tm') sccs'))))
        (persistent! sccs)))))

(defn- csr-kosaraju
  "Iterative two-pass primitive-array Kosaraju SCC over a `CSRGraph`,
   reusing its CSC arrays with zero transpose allocation. O(V + E)."
  [g]
  (let [n  (long (:n g))
        bi (csr/ensure-bidirectional g)
        ns (:nodes bi)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets bi)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets bi)
        #?(:clj ^ints in-off :cljs in-off)   (:in-offsets bi)
        #?(:clj ^ints in-tgt :cljs in-tgt)   (:in-targets bi)
        #?(:clj ^bytes vis :cljs vis)        (csr/make-bytes n)
        #?(:clj ^ints v-stk :cljs v-stk)     (csr/make-ints n)
        #?(:clj ^ints k-stk :cljs k-stk)     (csr/make-ints n)
        #?(:clj ^ints fin :cljs fin)         (csr/make-ints n)]
    ;; Pass 1: iterative DFS finish order on outgoing edges
    (loop [start 0 f-cnt 0]
      (when (< start n)
        (if (not= (aget vis start) 0)
          (recur (inc start) f-cnt)
          (do
            (aset vis start (byte 1))
            (aset v-stk 0 (int start))
            (aset k-stk 0 (aget out-off start))
            (let [fc' (loop [sp 0 fc f-cnt]
                        (if (>= sp 0)
                          (let [u  (aget v-stk sp)
                                k  (aget k-stk sp)
                                hi (aget out-off (inc u))]
                            (if (< k hi)
                              (let [v (aget out-tgt k)]
                                (aset k-stk sp (int (inc k)))
                                (if (zero? (aget vis v))
                                  (do
                                    (aset vis v (byte 1))
                                    (let [sp' (inc sp)]
                                      (aset v-stk sp' v)
                                      (aset k-stk sp' (aget out-off v))
                                      (recur sp' fc)))
                                  (recur sp fc)))
                              (do
                                (aset fin fc u)
                                (recur (dec sp) (inc fc)))))
                          fc))]
              (recur (inc start) (long fc')))))))
    ;; Pass 2: reverse finish order on incoming CSC edges
    (let [#?(:clj ^bytes vis2 :cljs vis2) (csr/make-bytes n)]
      (loop [fi   (dec n)
             sccs (transient [])]
        (if (>= fi 0)
          (let [start (aget fin fi)]
            (if (not= (aget vis2 start) 0)
              (recur (dec fi) sccs)
              (do
                (aset vis2 start (byte 1))
                (aset v-stk 0 start)
                (let [comp (loop [sp 0 c (transient [])]
                             (if (>= sp 0)
                               (let [u   (aget v-stk sp)
                                     id  (if (some? ns) (nth ns u) u)
                                     lo  (aget in-off u)
                                     hi  (aget in-off (inc u))
                                     sp' (loop [k lo s (dec sp)]
                                           (if (< k hi)
                                             (let [w (aget in-tgt k)]
                                               (if (zero? (aget vis2 w))
                                                 (do
                                                   (aset vis2 w (byte 1))
                                                   (let [s' (inc s)]
                                                     (aset v-stk s' w)
                                                     (recur (inc k) s')))
                                                 (recur (inc k) s)))
                                             s))]
                                 (recur (long sp') (conj! c id)))
                               (persistent! c)))]
                  (recur (dec fi) (conj! sccs comp))))))
          (persistent! sccs))))))

(defn tarjan
  "Finds all strongly connected components of `g` using iterative Tarjan's
   algorithm.

   Returns a vector of component vectors (each non-empty) in reverse
   topological order of the condensation DAG.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (if (csr/csr? g)
    (csr-tarjan g)
    (let [out (:out-edges g)]
      (loop [remaining (keys (:nodes g))
             idx-cnt   0
             indices   {}
             lowlinks  {}
             on-stack  #{}
             t-stack   ()
             sccs      (transient [])]
        (if-let [start (first remaining)]
          (if (contains? indices start)
            (recur (rest remaining) idx-cnt indices lowlinks on-stack t-stack sccs)
            ;; Iterative DFS call stack frames: [node nbrs-seq]
            (let [init-nbrs (seq (keys (get out start)))
                  [ic idxs lows on-s ts out-sccs]
                  (loop [call-stk (list [start init-nbrs])
                         ic       (inc idx-cnt)
                         idxs     (assoc indices start idx-cnt)
                         lows     (assoc lowlinks start idx-cnt)
                         on-s     (conj on-stack start)
                         ts       (conj t-stack start)
                         out-sccs sccs]
                    (if-let [[u nbrs] (first call-stk)]
                      (if-let [v (first nbrs)]
                        (let [call-stk' (conj (rest call-stk) [u (next nbrs)])]
                          (cond
                            (not (contains? idxs v))
                            (recur (conj call-stk' [v (seq (keys (get out v)))])
                                   (inc ic)
                                   (assoc idxs v ic)
                                   (assoc lows v ic)
                                   (conj on-s v)
                                   (conj ts v)
                                   out-sccs)

                            (contains? on-s v)
                            (recur call-stk'
                                   ic
                                   idxs
                                   (update lows u min (get idxs v))
                                   on-s
                                   ts
                                   out-sccs)

                            :else
                            (recur call-stk' ic idxs lows on-s ts out-sccs)))
                        ;; All neighbors of u processed: pop frame, propagate lowlink to parent
                        (let [rest-call (rest call-stk)
                              low-u     (get lows u)
                              lows'     (if-let [[parent _] (first rest-call)]
                                          (update lows parent min low-u)
                                          lows)]
                          (if (= low-u (get idxs u))
                            ;; u is an SCC root: pop Tarjan stack up to u
                            (let [[comp ts' on-s']
                                  (loop [s  ts
                                         os on-s
                                         c  (transient [])]
                                    (let [w   (first s)
                                          s'  (rest s)
                                          os' (disj os w)
                                          c'  (conj! c w)]
                                      (if (= w u)
                                        [(persistent! c') s' os']
                                        (recur s' os' c'))))]
                              (recur rest-call ic idxs lows' on-s' ts' (conj! out-sccs comp)))
                            (recur rest-call ic idxs lows' on-s ts out-sccs))))
                      [ic idxs lows on-s ts out-sccs]))]
              (recur (rest remaining) (long ic) idxs lows on-s ts out-sccs)))
          (persistent! sccs))))))

(defn- finish-order
  "Iterative DFS computing vertices ordered by descending finish time."
  [g]
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           visited   #{}
           finished  ()]
      (if-let [start (first remaining)]
        (if (contains? visited start)
          (recur (rest remaining) visited finished)
          (let [[vis fin]
                (loop [call-stk (list [start (seq (keys (get out start)))])
                       vis      (conj visited start)
                       fin      finished]
                  (if-let [[u nbrs] (first call-stk)]
                    (if-let [v (first nbrs)]
                      (let [call-stk' (conj (rest call-stk) [u (next nbrs)])]
                        (if (contains? vis v)
                          (recur call-stk' vis fin)
                          (recur (conj call-stk' [v (seq (keys (get out v)))])
                                 (conj vis v)
                                 fin)))
                      (recur (rest call-stk) vis (conj fin u)))
                    [vis fin]))]
            (recur (rest remaining) vis fin)))
        finished))))

(defn kosaraju
  "Finds all strongly connected components of `g` using iterative two-pass
   Kosaraju's algorithm, leveraging Jaal's O(1) `model/transpose`.

   Returns a vector of component vectors (in topological order of the
   condensation DAG).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (if (csr/csr? g)
    (csr-kosaraju g)
    (let [order (finish-order g)
          gt    (model/transpose g)
          out-t (:out-edges gt)]
      (loop [rem     order
             visited #{}
             sccs    (transient [])]
        (if-let [start (first rem)]
          (if (contains? visited start)
            (recur (rest rem) visited sccs)
            (let [[vis' comp]
                  (loop [stk (list start)
                         vis (conj visited start)
                         c   (transient [])]
                    (if-let [u (first stk)]
                      (let [[stk' vis']
                            (reduce (fn [[s vset] w]
                                      (if (contains? vset w)
                                        [s vset]
                                        [(conj s w) (conj vset w)]))
                                    [(rest stk) vis]
                                    (keys (get out-t u)))]
                        (recur stk' vis' (conj! c u)))
                      [vis (persistent! c)]))]
              (recur (rest rem) vis' (conj! sccs comp))))
          (persistent! sccs))))))

(def ^{:arglists '([g])} strongly-connected-components
  "Alias for `tarjan`. Finds all strongly connected components of `g`."
  tarjan)

(defn condensation
  "Computes the SCC condensation DAG of graph `g`.

   Collapses each strongly connected component into a single vertex `scc-id`
   (0-based index matching `tarjan`) whose node data is `{:nodes scc-vec, :size n}`,
   with a directed edge `su -> sv` whenever `g` has an edge between distinct SCCs.

   Returns `{:dag <jaal.dag.DAG>, :node->scc {node-id scc-id ...}, :sccs [[...] ...]}`.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (let [sccs      (tarjan g)
        node->scc (reduce-kv (fn [m scc-id members]
                               (reduce (fn [m2 u] (assoc m2 u scc-id)) m members))
                             {}
                             sccs)
        dag0      (reduce-kv (fn [d scc-id members]
                               (model/add-node d scc-id {:nodes members
                                                         :size  (count members)}))
                             (model/directed)
                             sccs)
        dag-graph (if (csr/csr? g)
                    (let [n (long (:n g))
                          #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
                          #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
                          #?(:clj ^ints scc-of :cljs scc-of)   (csr/make-ints n)]
                      (loop [i 0]
                        (when (< i n)
                          (aset scc-of i (int (get node->scc (csr/idx->node g i))))
                          (recur (inc i))))
                      (loop [u 0 d dag0]
                        (if (< u n)
                          (let [su (aget scc-of u)
                                lo (aget out-off u)
                                hi (aget out-off (inc u))
                                d' (loop [k lo acc d]
                                     (if (< k hi)
                                       (let [sv (aget scc-of (aget out-tgt k))]
                                         (if (or (= su sv) (model/has-edge? acc su sv))
                                           (recur (inc k) acc)
                                           (recur (inc k) (model/add-edge acc su sv 1))))
                                       acc))]
                            (recur (inc u) d'))
                          d)))
                    (reduce-kv (fn [d u nbrs]
                                 (let [su (get node->scc u)]
                                   (reduce-kv (fn [d2 v _]
                                                (let [sv (get node->scc v)]
                                                  (if (or (= su sv) (model/has-edge? d2 su sv))
                                                    d2
                                                    (model/add-edge d2 su sv 1))))
                                              d
                                              nbrs)))
                               dag0
                               (:out-edges g)))]
    {:dag       (dag/->DAG dag-graph)
     :node->scc node->scc
     :sccs      sccs}))

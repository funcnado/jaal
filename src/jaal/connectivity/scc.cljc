(ns jaal.connectivity.scc
  "Strongly Connected Components (SCC) algorithms for directed graphs.

   Both Tarjan's (single-pass) and Kosaraju's (two-pass using O(1) `transpose`)
   are implemented iteratively for O(V + E) time and stack safety on deep graphs."
  (:require [jaal.dag :as dag]
            [jaal.model :as model]))

(defn tarjan
  "Finds all strongly connected components of `g` using iterative Tarjan's
   algorithm.

   Returns a vector of component vectors (each non-empty) in reverse
   topological order of the condensation DAG.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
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
        (persistent! sccs)))))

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
        (persistent! sccs)))))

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
        dag-graph (reduce-kv (fn [d u nbrs]
                               (let [su (get node->scc u)]
                                 (reduce-kv (fn [d2 v _]
                                              (let [sv (get node->scc v)]
                                                (if (or (= su sv) (model/has-edge? d2 su sv))
                                                  d2
                                                  (model/add-edge d2 su sv 1))))
                                            d
                                            nbrs)))
                             dag0
                             (:out-edges g))]
    {:dag       (dag/->DAG dag-graph)
     :node->scc node->scc
     :sccs      sccs}))

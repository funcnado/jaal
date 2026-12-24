(ns jaal.property.planarity
  "Exact linear-time planarity testing, combinatorial planar embeddings, face
   extraction, and Kuratowski (K5 / K3,3 subdivision) witnesses for undirected
   graphs.

   Uses Brandes' Left-Right Planarity Algorithm (O(V) time, O(V) space) with
   stack-safe iterative traversals and portable typed integer arrays."
  (:require [jaal.csr :as csr]
            [jaal.model :as model]
            [jaal.property.bipartite :as bipartite]))

;; =============================================================================
;; Portable Primitive Int-Array Helpers
;; =============================================================================

(def ^:private make-ints csr/make-ints)

(defn- make-ints-filled
  [n v]
  (let [#?(:clj ^ints a :cljs a) (make-ints n)
        n (int n)
        v (int v)]
    (loop [i (int 0)]
      (when (< i n)
        (aset a i v)
        (recur (inc i))))
    a))

;; =============================================================================
;; Graph Packing (Simple Undirected Edges -> Flat Adjacency Lists)
;; =============================================================================

(defn- pack-undirected
  "Packs simple undirected graph `g` (ignoring self-loops) into flat primitive
   arrays. Returns `nil` immediately if Euler's bound `m > 3n - 6` fails."
  [g]
  (let [nodes     (vec (keys (:nodes g)))
        n         (count nodes)
        out-edges (:out-edges g)
        node->idx (loop [i (int 0)
                         m (transient {})]
                    (if (< i n)
                      (recur (inc i) (assoc! m (nth nodes i) i))
                      (persistent! m)))
        ;; Count simple edges first so we fail fast on Euler's bound
        m         (loop [i (int 0)
                         c (long 0)]
                    (if (< i n)
                      (let [u    (nth nodes i)
                            nbrs (get out-edges u)
                            c'   (long (if (seq nbrs)
                                         (reduce-kv
                                          (fn [acc v _]
                                            (let [j (int (get node->idx v))]
                                              (if (< i j) (inc (long acc)) (long acc))))
                                          c
                                          nbrs)
                                         c))]
                        (recur (inc i) c'))
                      (int c)))]
    (when (or (< n 3) (<= m (- (* 3 n) 6)))
      (let [#?(:clj ^ints head :cljs head)       (make-ints-filled n -1)
            #?(:clj ^ints he-to :cljs he-to)     (make-ints (* 2 m))
            #?(:clj ^ints he-eid :cljs he-eid)   (make-ints (* 2 m))
            #?(:clj ^ints he-next :cljs he-next) (make-ints-filled (* 2 m) -1)]
        (loop [i   (int 0)
               eid (long 0)]
          (when (< i n)
            (let [u    (nth nodes i)
                  nbrs (get out-edges u)
                  eid' (long (if (seq nbrs)
                               (reduce-kv
                                (fn [e v _]
                                  (let [j (int (get node->idx v))]
                                    (if (< i j)
                                      (let [e  (int e)
                                            h0 (* 2 e)
                                            h1 (inc h0)]
                                        (aset he-to h0 j)
                                        (aset he-eid h0 e)
                                        (aset he-next h0 (aget head i))
                                        (aset head i h0)
                                        (aset he-to h1 i)
                                        (aset he-eid h1 e)
                                        (aset he-next h1 (aget head j))
                                        (aset head j h1)
                                        (inc e))
                                      (int e))))
                                eid
                                nbrs)
                               eid))]
              (recur (inc i) eid'))))
        {:nodes   nodes
         :n       n
         :m       m
         :head    head
         :he-to   he-to
         :he-eid  he-eid
         :he-next he-next}))))

;; =============================================================================
;; Brandes Left-Right Planarity: Phase 1 (DFS Orientation & Lowpoints)
;; =============================================================================

(defn- update-parent-lowpt!
  [#?(:clj ^ints lowpt :cljs lowpt)
   #?(:clj ^ints lowpt2 :cljs lowpt2)
   pe lp lp2]
  (let [pe  (int pe)
        lp  (int lp)
        lp2 (int lp2)
        plp (aget lowpt pe)]
    (cond
      (< lp plp)
      (do
        (aset lowpt2 pe (int (min plp lp2)))
        (aset lowpt pe lp))

      (> lp plp)
      (aset lowpt2 pe (int (min (aget lowpt2 pe) lp)))

      :else
      (aset lowpt2 pe (int (min (aget lowpt2 pe) lp2))))))

(defn- lr-phase1!
  "Iterative DFS1: orients all edges, computes 1-based `height`, `parent-edge`,
   `lowpt`, `lowpt2`, `nesting-depth`, and DFS component `roots`."
  [packed]
  (let [n (int (:n packed))
        m (int (:m packed))
        #?(:clj ^ints head :cljs head)       (:head packed)
        #?(:clj ^ints he-to :cljs he-to)     (:he-to packed)
        #?(:clj ^ints he-eid :cljs he-eid)   (:he-eid packed)
        #?(:clj ^ints he-next :cljs he-next) (:he-next packed)
        #?(:clj ^ints height :cljs height)   (make-ints n)
        #?(:clj ^ints parent-e :cljs parent-e) (make-ints-filled n -1)
        #?(:clj ^ints etype :cljs etype)     (make-ints m)
        #?(:clj ^ints esrc :cljs esrc)       (make-ints m)
        #?(:clj ^ints edst :cljs edst)       (make-ints m)
        #?(:clj ^ints lowpt :cljs lowpt)     (make-ints m)
        #?(:clj ^ints lowpt2 :cljs lowpt2)   (make-ints m)
        #?(:clj ^ints ndepth :cljs ndepth)   (make-ints m)
        #?(:clj ^ints st-u :cljs st-u)       (make-ints n)
        #?(:clj ^ints st-h :cljs st-h)       (make-ints n)
        roots (loop [r   (int 0)
                     acc (transient [])]
                (if (< r n)
                  (if (zero? (aget height r))
                    (do
                      (aset height r (int 1))
                      (aset st-u 0 r)
                      (aset st-h 0 (aget head r))
                      (loop [sp (int 0)]
                        (when (>= sp 0)
                          (let [u (aget st-u sp)
                                h (aget st-h sp)]
                            (if (= h -1)
                              ;; Finished vertex u: finalize parent edge nesting-depth & propagate lowpt
                              (let [pe (aget parent-e u)]
                                (when (not= pe -1)
                                  (let [p   (aget esrc pe)
                                        lp  (aget lowpt pe)
                                        lp2 (aget lowpt2 pe)
                                        nd  (if (< lp2 (aget height p))
                                              (inc (* 2 lp))
                                              (* 2 lp))]
                                    (aset ndepth pe (int nd))
                                    (let [ppe (aget parent-e p)]
                                      (when (not= ppe -1)
                                        (update-parent-lowpt! lowpt lowpt2 ppe lp lp2)))))
                                (recur (dec sp)))
                              (do
                                (aset st-h sp (aget he-next h))
                                (let [e (aget he-eid h)]
                                  (if (not= 0 (aget etype e))
                                    (recur sp)
                                    (let [v  (aget he-to h)
                                          hu (aget height u)
                                          hv (aget height v)]
                                      (aset esrc e u)
                                      (aset edst e v)
                                      (if (zero? hv)
                                        ;; Tree edge u -> v
                                        (let [sp' (inc sp)]
                                          (aset etype e (int 1))
                                          (aset parent-e v e)
                                          (aset height v (int (inc hu)))
                                          (aset lowpt e hu)
                                          (aset lowpt2 e hu)
                                          (aset st-u sp' v)
                                          (aset st-h sp' (aget head v))
                                          (recur sp'))
                                        ;; Back edge u -> v
                                        (do
                                          (aset etype e (int 2))
                                          (aset lowpt e hv)
                                          (aset lowpt2 e hu)
                                          (aset ndepth e (int (* 2 hv)))
                                          (let [pe (aget parent-e u)]
                                            (when (not= pe -1)
                                              (update-parent-lowpt! lowpt lowpt2 pe hv hu)))
                                          (recur sp)))))))))))
                      (recur (inc r) (conj! acc r)))
                    (recur (inc r) acc))
                  (persistent! acc)))]
    {:n        n
     :m        m
     :nodes    (:nodes packed)
     :roots    roots
     :height   height
     :parent-e parent-e
     :etype    etype
     :esrc     esrc
     :edst     edst
     :lowpt    lowpt
     :ndepth   ndepth}))

(defn- bucket-sort-oriented!
  "Rebuilds `oriented-head` / `oriented-next` in non-decreasing order of
   `(key-fn e)` in O(n + m) time using counting/bucket sort. Keys must lie in
   `[0, num-buckets)`."
  [n m
   #?(:clj ^ints esrc :cljs esrc)
   #?(:clj ^ints o-head :cljs o-head)
   #?(:clj ^ints o-next :cljs o-next)
   #?(:clj ^ints b-head :cljs b-head)
   #?(:clj ^ints b-next :cljs b-next)
   num-buckets key-fn]
  (let [n           (int n)
        m           (int m)
        num-buckets (int num-buckets)]
    (loop [b (int 0)]
      (when (< b num-buckets)
        (aset b-head b (int -1))
        (recur (inc b))))
    (loop [e (int 0)]
      (when (< e m)
        (let [b (int (key-fn e))]
          (aset b-next e (aget b-head b))
          (aset b-head b e))
        (recur (inc e))))
    (loop [u (int 0)]
      (when (< u n)
        (aset o-head u (int -1))
        (recur (inc u))))
    (loop [b (dec num-buckets)]
      (when (>= b 0)
        (loop [e (aget b-head b)]
          (when (not= e -1)
            (let [nxt (aget b-next e)
                  u   (aget esrc e)]
              (aset o-next e (aget o-head u))
              (aset o-head u e)
              (recur nxt))))
        (recur (dec b))))))

;; =============================================================================
;; Brandes Left-Right Planarity: Phase 2 (Conflict-Pair Testing)
;; =============================================================================

(defn- pair-lowest
  #?(:clj ^long [^ints lowpt ^ints s-ll ^ints s-rl idx]
     :cljs [lowpt s-ll s-rl idx])
  (let [idx (int idx)
        ll  (aget s-ll idx)
        rl  (aget s-rl idx)]
    (if (= ll -1)
      (aget lowpt rl)
      (if (= rl -1)
        (aget lowpt ll)
        (min (aget lowpt ll) (aget lowpt rl))))))

(defn- add-constraints!
  "Brandes Algorithm 4. Merges return edges of `e-i` with conflicting siblings
   of `e`. Returns the new conflict stack top (`>= -1`), or `-2` if non-planar."
  #?(:clj
     [e-i e s-top
      ^ints lowpt ^ints lowpt-e ^ints s-bot ^ints eref
      ^ints s-ll ^ints s-lh ^ints s-rl ^ints s-rh]
     :cljs
     [e-i e s-top
      lowpt lowpt-e s-bot eref
      s-ll s-lh s-rl s-rh])
  (let [e-i   (int e-i)
        e     (int e)
        sb-ei (aget s-bot e-i)
        lp-e  (aget lowpt e)
        lpe-e (aget lowpt-e e)
        ;; Phase A: merge return edges of e-i into P.R
        res-a (loop [top  (int s-top)
                     p-rl (int -1)
                     p-rh (int -1)]
                (if (<= top sb-ei)
                  [top p-rl p-rh]
                  (let [ll0   (aget s-ll top)
                        lh0   (aget s-lh top)
                        rl0   (aget s-rl top)
                        rh0   (aget s-rh top)
                        swap? (not= ll0 -1)
                        q-ll  (int (if swap? rl0 ll0))
                        q-rl  (int (if swap? ll0 rl0))
                        q-rh  (int (if swap? lh0 rh0))]
                    (when (= q-ll -1)
                      (if (> (aget lowpt q-rl) lp-e)
                        (if (= p-rl -1)
                          (recur (dec top) q-rl q-rh)
                          (do
                            (aset eref p-rl q-rh)
                            (recur (dec top) q-rl p-rh)))
                        (do
                          (aset eref q-rl lpe-e)
                          (recur (dec top) p-rl p-rh)))))))]
    (if (nil? res-a)
      -2
      ;; Phase B: merge conflicting return edges of e_1..e_{i-1} into P.L
      (let [sb-e  (aget s-bot e)
            lp-ei (aget lowpt e-i)
            top0  (int (nth res-a 0))
            p-rl0 (int (nth res-a 1))
            p-rh0 (int (nth res-a 2))]
        (loop [top  top0
               p-ll (int -1)
               p-lh (int -1)
               p-rl p-rl0
               p-rh p-rh0]
          (let [c-l (and (> top sb-e)
                         (let [lh (aget s-lh top)]
                           (and (not= lh -1) (> (aget lowpt lh) lp-ei))))
                c-r (and (> top sb-e)
                         (let [rh (aget s-rh top)]
                           (and (not= rh -1) (> (aget lowpt rh) lp-ei))))]
            (if-not (or c-l c-r)
              ;; Push P onto S if non-empty
              (if (or (not= p-ll -1) (not= p-rl -1))
                (let [top' (inc top)]
                  (aset s-ll top' (int p-ll))
                  (aset s-lh top' (int p-lh))
                  (aset s-rl top' (int p-rl))
                  (aset s-rh top' (int p-rh))
                  top')
                top)
              (let [ll0   (aget s-ll top)
                    lh0   (aget s-lh top)
                    rl0   (aget s-rl top)
                    rh0   (aget s-rh top)
                    swap? (and (not= rh0 -1) (> (aget lowpt rh0) lp-ei))
                    q-ll  (int (if swap? rl0 ll0))
                    q-lh  (int (if swap? rh0 lh0))
                    q-rl  (int (if swap? ll0 rl0))
                    q-rh  (int (if swap? lh0 rh0))]
                (if (and (not= q-rh -1) (> (aget lowpt q-rh) lp-ei))
                  -2 ;; Non-planar
                  (let [;; Merge Q.R (below lowpt[e-i]) into P.R
                        p-rh' (int (if (and (not= q-rl -1) (= p-rl -1)) q-rh p-rh))
                        p-rl' (int (if (not= q-rl -1)
                                     (do
                                       (when (not= p-rl -1)
                                         (aset eref p-rl q-rh))
                                       q-rl)
                                     p-rl))
                        ;; Merge Q.L into P.L
                        p-lh' (int (if (= p-ll -1) q-lh p-lh))
                        p-ll' (int (do
                                     (when (not= p-ll -1)
                                       (aset eref p-ll q-lh))
                                     q-ll))]
                    (recur (dec top) p-ll' p-lh' p-rl' p-rh')))))))))))

(defn- trim-back-edges!
  "Brandes Algorithm 5. Removes back edges ending at ancestor `u` from the top
   of conflict stack `S` (within `e`'s frame above `sb-e`). Returns new `s-top`."
  #?(:clj
     [u hu sb-e s-top
      ^ints lowpt ^ints edst ^ints eref ^ints side
      ^ints s-ll ^ints s-lh ^ints s-rl ^ints s-rh]
     :cljs
     [u hu sb-e s-top
      lowpt edst eref side
      s-ll s-lh s-rl s-rh])
  (let [u    (int u)
        hu   (int hu)
        sb-e (int sb-e)
        ;; Drop entire conflict pairs returning solely to u
        top  (loop [top (int s-top)]
               (if (and (> top sb-e)
                        (= (pair-lowest lowpt s-ll s-rl top) hu))
                 (let [ll (aget s-ll top)]
                   (when (not= ll -1)
                     (aset side ll (int -1)))
                   (recur (dec top)))
                 top))]
    (when (> top sb-e)
      (let [ll0 (aget s-ll top)
            lh0 (aget s-lh top)
            rl0 (aget s-rl top)
            rh0 (aget s-rh top)
            ;; Trim left interval
            lh1 (int (loop [h lh0]
                       (if (and (not= h -1) (= (aget edst h) u))
                         (recur (aget eref h))
                         h)))
            ll1 (int (if (and (= lh1 -1) (not= ll0 -1))
                       (do
                         (aset eref ll0 rl0)
                         (aset side ll0 (int -1))
                         -1)
                       ll0))
            ;; Trim right interval
            rh1 (int (loop [h rh0]
                       (if (and (not= h -1) (= (aget edst h) u))
                         (recur (aget eref h))
                         h)))
            rl1 (int (if (and (= rh1 -1) (not= rl0 -1))
                       (do
                         (aset eref rl0 ll1)
                         (aset side rl0 (int -1))
                         -1)
                       rl0))]
        (aset s-ll top ll1)
        (aset s-lh top lh1)
        (aset s-rl top rl1)
        (aset s-rh top rh1)))
    top))

(defn- lr-phase2!
  "Iterative DFS2: tests left-right planarity and records `eref` and `side`
   constraints. Returns updated state map if planar, or `nil` if non-planar."
  [st]
  (let [n (int (:n st))
        m (int (:m st))
        #?(:clj ^ints height :cljs height)     (:height st)
        #?(:clj ^ints parent-e :cljs parent-e) (:parent-e st)
        #?(:clj ^ints etype :cljs etype)       (:etype st)
        #?(:clj ^ints esrc :cljs esrc)         (:esrc st)
        #?(:clj ^ints edst :cljs edst)         (:edst st)
        #?(:clj ^ints lowpt :cljs lowpt)       (:lowpt st)
        #?(:clj ^ints ndepth :cljs ndepth)     (:ndepth st)
        #?(:clj ^ints o-head :cljs o-head)     (make-ints-filled n -1)
        #?(:clj ^ints o-next :cljs o-next)     (make-ints-filled m -1)
        #?(:clj ^ints b-head :cljs b-head)     (make-ints (+ (* 2 n) 2))
        #?(:clj ^ints b-next :cljs b-next)     (make-ints m)
        #?(:clj ^ints s-bot :cljs s-bot)       (make-ints-filled m -1)
        #?(:clj ^ints lowpt-e :cljs lowpt-e)   (make-ints-filled m -1)
        #?(:clj ^ints eref :cljs eref)         (make-ints-filled m -1)
        #?(:clj ^ints side :cljs side)         (make-ints-filled m 1)
        cap (+ m 2)
        #?(:clj ^ints s-ll :cljs s-ll)         (make-ints cap)
        #?(:clj ^ints s-lh :cljs s-lh)         (make-ints cap)
        #?(:clj ^ints s-rl :cljs s-rl)         (make-ints cap)
        #?(:clj ^ints s-rh :cljs s-rh)         (make-ints cap)
        #?(:clj ^ints st-v :cljs st-v)         (make-ints n)
        #?(:clj ^ints st-e :cljs st-e)         (make-ints n)
        #?(:clj ^ints st-ret :cljs st-ret)     (make-ints n)]
    ;; Sort outgoing oriented edges by non-decreasing nesting-depth
    (bucket-sort-oriented! n m esrc o-head o-next b-head b-next (+ (* 2 n) 2)
                           #(aget ndepth (int %)))
    (when (loop [roots (:roots st)
                 s-top (long -1)]
            (if-let [r (first roots)]
              (do
                (aset st-v 0 (int r))
                (aset st-e 0 (aget o-head (int r)))
                (aset st-ret 0 (int 0))
                (let [s-top'
                      (long
                       (loop [sp    (int 0)
                              s-top s-top]
                         (if (neg? sp)
                           s-top
                           (let [v    (aget st-v sp)
                                 e-i  (aget st-e sp)
                                 ret? (aget st-ret sp)]
                             (cond
                               ;; Returned from recursive DFS2 on tree edge e-i
                               (= ret? 1)
                               (let [s-top1 (long (if (< (aget lowpt e-i) (aget height v))
                                                    (let [pe (aget parent-e v)]
                                                      (if (= e-i (aget o-head v))
                                                        (do
                                                          (aset lowpt-e pe (aget lowpt-e e-i))
                                                          s-top)
                                                        (add-constraints!
                                                         e-i pe s-top lowpt lowpt-e s-bot eref
                                                         s-ll s-lh s-rl s-rh)))
                                                    s-top))]
                                 (if (= s-top1 -2)
                                   -2
                                   (do
                                     (aset st-e sp (aget o-next e-i))
                                     (aset st-ret sp (int 0))
                                     (recur sp s-top1))))

                               ;; Start next outgoing edge e-i of v
                               (not= e-i -1)
                               (do
                                 (aset s-bot e-i (int s-top))
                                 (if (= (aget etype e-i) 1)
                                   ;; Tree edge: descend into w
                                   (let [w   (aget edst e-i)
                                         sp' (inc sp)]
                                     (aset st-ret sp (int 1))
                                     (aset st-v sp' w)
                                     (aset st-e sp' (aget o-head w))
                                     (aset st-ret sp' (int 0))
                                     (recur sp' s-top))
                                   ;; Back edge: push singleton conflict pair & integrate
                                   (let [s-top1 (inc s-top)]
                                     (aset lowpt-e e-i e-i)
                                     (aset s-ll s-top1 (int -1))
                                     (aset s-lh s-top1 (int -1))
                                     (aset s-rl s-top1 e-i)
                                     (aset s-rh s-top1 e-i)
                                     (let [s-top2 (long (if (< (aget lowpt e-i) (aget height v))
                                                          (let [pe (aget parent-e v)]
                                                            (if (= e-i (aget o-head v))
                                                              (do
                                                                (aset lowpt-e pe (aget lowpt-e e-i))
                                                                s-top1)
                                                              (add-constraints!
                                                               e-i pe s-top1 lowpt lowpt-e s-bot eref
                                                               s-ll s-lh s-rl s-rh)))
                                                          s-top1))]
                                       (if (= s-top2 -2)
                                         -2
                                         (do
                                           (aset st-e sp (aget o-next e-i))
                                           (recur sp s-top2)))))))

                               ;; Finished all outgoing edges of v
                               :else
                               (let [pe (aget parent-e v)]
                                 (if (= pe -1)
                                   (recur (dec sp) s-top)
                                   (let [u      (aget esrc pe)
                                         hu     (aget height u)
                                         s-top1 (long (trim-back-edges!
                                                       u hu (aget s-bot pe) s-top
                                                       lowpt edst eref side
                                                       s-ll s-lh s-rl s-rh))]
                                     (when (< (aget lowpt pe) hu)
                                       (let [hl (aget s-lh s-top1)
                                             hr (aget s-rh s-top1)]
                                         (if (and (not= hl -1)
                                                  (or (= hr -1)
                                                      (> (aget lowpt hl) (aget lowpt hr))))
                                           (aset eref pe hl)
                                           (aset eref pe hr))))
                                     (recur (dec sp) s-top1)))))))))]
                  (if (= s-top' -2)
                    false
                    (recur (next roots) s-top'))))
              true))
      (assoc st
             :o-head o-head
             :o-next o-next
             :eref   eref
             :side   side))))

;; =============================================================================
;; Brandes Left-Right Planarity: Phase 3 (Signs & Combinatorial Embedding)
;; =============================================================================

(defn- resolve-signs!
  "Resolves all relative `eref` chains into absolute `side` (+1 / -1) iteratively
   with path compression in O(m) time."
  [m
   #?(:clj ^ints eref :cljs eref)
   #?(:clj ^ints side :cljs side)]
  (let [m (int m)
        #?(:clj ^ints chain :cljs chain) (make-ints m)]
    (loop [e (int 0)]
      (when (< e m)
        (when (not= (aget eref e) -1)
          (let [cnt (loop [cur e
                           k   (int 0)]
                      (let [r (aget eref cur)]
                        (if (= r -1)
                          k
                          (do
                            (aset chain k cur)
                            (recur r (inc k))))))]
            (loop [i (dec cnt)]
              (when (>= i 0)
                (let [x (aget chain i)
                      r (aget eref x)]
                  (aset side x (int (* (aget side x) (aget side r))))
                  (aset eref x (int -1)))
                (recur (dec i))))))
        (recur (inc e))))))

(defn- emb-push-front!
  [#?(:clj ^ints emb-head :cljs emb-head)
   #?(:clj ^ints emb-prev :cljs emb-prev)
   #?(:clj ^ints emb-next :cljs emb-next)
   v he]
  (let [v  (int v)
        he (int he)
        hd (aget emb-head v)]
    (if (= hd -1)
      (do
        (aset emb-head v he)
        (aset emb-prev he he)
        (aset emb-next he he))
      (let [tl (aget emb-prev hd)]
        (aset emb-next tl he)
        (aset emb-prev he tl)
        (aset emb-next he hd)
        (aset emb-prev hd he)
        (aset emb-head v he)))))

(defn- emb-push-back!
  [#?(:clj ^ints emb-head :cljs emb-head)
   #?(:clj ^ints emb-prev :cljs emb-prev)
   #?(:clj ^ints emb-next :cljs emb-next)
   v he]
  (let [v  (int v)
        he (int he)
        hd (aget emb-head v)]
    (if (= hd -1)
      (do
        (aset emb-head v he)
        (aset emb-prev he he)
        (aset emb-next he he))
      (let [tl (aget emb-prev hd)]
        (aset emb-next tl he)
        (aset emb-prev he tl)
        (aset emb-next he hd)
        (aset emb-prev hd he)))))

(defn- emb-insert-before!
  [#?(:clj ^ints emb-head :cljs emb-head)
   #?(:clj ^ints emb-prev :cljs emb-prev)
   #?(:clj ^ints emb-next :cljs emb-next)
   v ref-he he]
  (let [v      (int v)
        ref-he (int ref-he)
        he     (int he)
        prv    (aget emb-prev ref-he)]
    (aset emb-next prv he)
    (aset emb-prev he prv)
    (aset emb-next he ref-he)
    (aset emb-prev ref-he he)
    (when (= ref-he (aget emb-head v))
      (aset emb-head v he))))

(defn- emb-insert-after!
  [#?(:clj ^ints emb-prev :cljs emb-prev)
   #?(:clj ^ints emb-next :cljs emb-next)
   ref-he he]
  (let [ref-he (int ref-he)
        he     (int he)
        nxt    (aget emb-next ref-he)]
    (aset emb-next ref-he he)
    (aset emb-prev he ref-he)
    (aset emb-next he nxt)
    (aset emb-prev nxt he)))

(defn- lr-phase3
  "Iterative DFS3: resolves signs, re-sorts outgoing edges by signed nesting
   depth, and constructs the exact cyclic combinatorial embedding `{u [nbrs]}`."
  [st]
  (let [n     (int (:n st))
        m     (int (:m st))
        nodes (:nodes st)
        #?(:clj ^ints etype :cljs etype)   (:etype st)
        #?(:clj ^ints esrc :cljs esrc)     (:esrc st)
        #?(:clj ^ints edst :cljs edst)     (:edst st)
        #?(:clj ^ints ndepth :cljs ndepth) (:ndepth st)
        #?(:clj ^ints o-head :cljs o-head) (:o-head st)
        #?(:clj ^ints o-next :cljs o-next) (:o-next st)
        #?(:clj ^ints eref :cljs eref)     (:eref st)
        #?(:clj ^ints side :cljs side)     (:side st)]
    (resolve-signs! m eref side)
    (let [off      (inc (* 2 n))
          nbuckets (+ (* 4 n) 3)
          #?(:clj ^ints b-head :cljs b-head)       (make-ints nbuckets)
          #?(:clj ^ints b-next :cljs b-next)       (make-ints m)
          #?(:clj ^ints emb-head :cljs emb-head)   (make-ints-filled n -1)
          #?(:clj ^ints emb-prev :cljs emb-prev)   (make-ints (* 2 m))
          #?(:clj ^ints emb-next :cljs emb-next)   (make-ints (* 2 m))
          #?(:clj ^ints left-ref :cljs left-ref)   (make-ints-filled n -1)
          #?(:clj ^ints right-ref :cljs right-ref) (make-ints-filled n -1)
          #?(:clj ^ints st-v :cljs st-v)           (make-ints n)
          #?(:clj ^ints st-e :cljs st-e)           (make-ints n)]
      ;; Sort outgoing oriented edges by signed nesting-depth = ndepth * side
      (bucket-sort-oriented! n m esrc o-head o-next b-head b-next nbuckets
                             #(+ off (* (aget ndepth (int %)) (aget side (int %)))))
      ;; Iterative DFS3 to assemble circular half-edge embedding lists
      (doseq [r (:roots st)]
        (let [r (int r)]
          (aset st-v 0 r)
          (aset st-e 0 (aget o-head r))
          (loop [sp (int 0)]
            (when (>= sp 0)
              (let [v   (aget st-v sp)
                    e-i (aget st-e sp)]
                (if (= e-i -1)
                  (recur (dec sp))
                  (let [w   (aget edst e-i)
                        he0 (* 2 e-i)
                        he1 (inc he0)]
                    (aset st-e sp (aget o-next e-i))
                    (emb-push-back! emb-head emb-prev emb-next v he0)
                    (if (= (aget etype e-i) 1)
                      ;; Tree edge v -> w
                      (let [sp' (inc sp)]
                        (aset left-ref v he0)
                        (aset right-ref v he0)
                        (emb-push-front! emb-head emb-prev emb-next w he1)
                        (aset st-v sp' w)
                        (aset st-e sp' (aget o-head w))
                        (recur sp'))
                      ;; Back edge v -> w
                      (do
                        (if (= (aget side e-i) 1)
                          (emb-insert-after! emb-prev emb-next (aget right-ref w) he1)
                          (do
                            (emb-insert-before! emb-head emb-prev emb-next w (aget left-ref w) he1)
                            (aset left-ref w he1)))
                        (recur sp))))))))))
      ;; Materialize combinatorial embedding map {node [nbr1 nbr2 ...]}
      (loop [u   (int 0)
             acc (transient {})]
        (if (< u n)
          (let [hd (aget emb-head u)
                nbrs (if (= hd -1)
                       []
                       (loop [he  hd
                              out (transient [])]
                         (let [eid (unsigned-bit-shift-right he 1)
                               nb  (if (zero? (bit-and he 1))
                                     (aget edst eid)
                                     (aget esrc eid))
                               out' (conj! out (nth nodes nb))
                               nxt  (aget emb-next he)]
                           (if (= nxt hd)
                             (persistent! out')
                             (recur nxt out')))))]
            (recur (inc u) (assoc! acc (nth nodes u) nbrs)))
          (persistent! acc))))))

(defn- ->graph
  "`CSRGraph` inputs are converted to a persistent `Graph` (the Left-Right
   implementation packs `:nodes` / `:out-edges` directly)."
  [g]
  (if (csr/csr? g) (csr/to-graph g) g))

;; =============================================================================
;; Public API: planar?, planar-embedding, embedding-faces, kuratowski-witness
;; =============================================================================

(defn planar-embedding
  "Computes an exact combinatorial planar embedding `{u [nbr1 nbr2 ...]}` for
   undirected graph `g` (mapping each vertex to its cyclic neighbor order), or
   returns `nil` if `g` is non-planar or directed.

   Self-loops are ignored for planarity. Every connected non-trivial component
   of the returned embedding satisfies Euler's formula `V - E + F = 2`.

   Time complexity: O(V). Space complexity: O(V)."
  [g0]
  (let [g (->graph g0)]
    (when (model/undirected? g)
      (let [n (count (:nodes g))]
        (if (zero? n)
          {}
          (when-let [packed (pack-undirected g)]
            (if (zero? (int (:m packed)))
              (zipmap (:nodes packed) (repeat []))
              (when-let [st2 (lr-phase2! (lr-phase1! packed))]
                (lr-phase3 st2)))))))))

(defn planar?
  "Returns `true` if `g` is an undirected planar graph (exact test via Brandes'
   linear-time Left-Right planarity algorithm). Returns `false` for directed
   graphs.

   Time complexity: O(V). Space complexity: O(V)."
  [g0]
  (let [g (->graph g0)]
    (if-not (model/undirected? g)
      false
      (let [n (count (:nodes g))]
        (if (<= n 4)
          true
          (if-let [packed (pack-undirected g)]
            (if (zero? (int (:m packed)))
              true
              (some? (lr-phase2! (lr-phase1! packed))))
            false))))))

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

   Time complexity: O(E * V)."
  [g0]
  (let [g (->graph g0)]
    (when (and (model/undirected? g) (not (planar? g)))
      (let [minimal (reduce-to-minimal-nonplanar g)
            ktype   (identify-kuratowski-type minimal)]
        {:type     ktype
         :nodes    (vec (keys (:nodes minimal)))
         :edges    (unique-undirected-edges minimal)
         :subgraph minimal}))))

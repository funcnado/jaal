(ns ^:no-doc jaal.community.impl.label-propagation
  "Asynchronous Label Propagation Algorithm (LPA) for fast near-linear
   community detection (Raghavan, Albert & Kumara 2007)."
  (:require [jaal.community.metrics :as metrics]
            [jaal.csr :as csr]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/from-opts opts))

(defn- csr-sym-loopless-arrays
  "Returns `[n off tgt wts]` with symmetric loopless weighted adjacency.
   Reuses undirected `CSRGraph` arrays directly when no custom `:weight-fn` is given."
  [g weight-fn custom-wf?]
  (let [n (long (:n g))]
    (if (and (csr/undirected? g) (not custom-wf?))
      [n (:out-offsets g) (:out-targets g) (:out-weights g)]
      (let [bi     (if (csr/undirected? g) g (csr/ensure-bidirectional g))
            undir? (csr/undirected? bi)
            #?(:clj ^ints o-off :cljs o-off)   (:out-offsets bi)
            #?(:clj ^ints o-tgt :cljs o-tgt)   (:out-targets bi)
            #?(:clj ^doubles o-w :cljs o-w)    (:out-weights bi)
            #?(:clj ^ints i-off :cljs i-off)   (:in-offsets bi)
            #?(:clj ^ints i-tgt :cljs i-tgt)   (:in-targets bi)
            #?(:clj ^doubles i-w :cljs i-w)    (:in-weights bi)
            unw?   (nil? o-w)
            #?(:clj ^ints s-off :cljs s-off)   (csr/make-ints (inc n))
            total
            (if undir?
              (loop [u 0 acc 0]
                (if (< u n)
                  (let [lo (aget o-off u)
                        hi (aget o-off (inc u))
                        c  (loop [k lo d 0]
                             (if (< k hi)
                               (recur (inc k) (if (= (aget o-tgt k) u) d (inc d)))
                               d))]
                    (aset s-off u (int acc))
                    (recur (inc u) (+ acc c)))
                  (do (aset s-off n (int acc)) acc)))
              (loop [u 0 acc 0]
                (if (< u n)
                  (let [hi-o (aget o-off (inc u))
                        hi-i (aget i-off (inc u))
                        c    (loop [p (aget o-off u) q (aget i-off u) d 0]
                               (cond
                                 (and (< p hi-o) (= (aget o-tgt p) u)) (recur (inc p) q d)
                                 (and (< q hi-i) (= (aget i-tgt q) u)) (recur p (inc q) d)
                                 (and (< p hi-o) (< q hi-i))
                                 (let [vo (aget o-tgt p) vi (aget i-tgt q)]
                                   (cond
                                     (= vo vi) (recur (inc p) (inc q) (inc d))
                                     (< vo vi) (recur (inc p) q (inc d))
                                     :else     (recur p (inc q) (inc d))))
                                 (< p hi-o) (recur (inc p) q (inc d))
                                 (< q hi-i) (recur p (inc q) (inc d))
                                 :else d))]
                    (aset s-off u (int acc))
                    (recur (inc u) (+ acc c)))
                  (do (aset s-off n (int acc)) acc))))
            #?(:clj ^ints s-tgt :cljs s-tgt)   (csr/make-ints total)
            #?(:clj ^doubles s-w :cljs s-w)    (csr/make-doubles total)]
        (if undir?
          (loop [u 0]
            (when (< u n)
              (let [hi-o (aget o-off (inc u))]
                (loop [k (aget o-off u) out (aget s-off u)]
                  (when (< k hi-o)
                    (let [v (aget o-tgt k)]
                      (if (= v u)
                        (recur (inc k) out)
                        (let [rw (if unw? 1 (aget o-w k))
                              wf (double (if custom-wf? (weight-fn rw) (if unw? 1.0 rw)))]
                          (aset s-tgt out v)
                          (aset s-w out wf)
                          (recur (inc k) (inc out))))))))
              (recur (inc u))))
          (loop [u 0]
            (when (< u n)
              (let [hi-o (aget o-off (inc u))
                    hi-i (aget i-off (inc u))]
                (loop [p (aget o-off u) q (aget i-off u) out (aget s-off u)]
                  (cond
                    (and (< p hi-o) (= (aget o-tgt p) u)) (recur (inc p) q out)
                    (and (< q hi-i) (= (aget i-tgt q) u)) (recur p (inc q) out)
                    (and (< p hi-o) (< q hi-i))
                    (let [vo (aget o-tgt p) vi (aget i-tgt q)]
                      (cond
                        (= vo vi)
                        (let [rwo (if unw? 1 (aget o-w p))
                              rwi (if unw? 1 (aget i-w q))
                              wo  (double (if custom-wf? (weight-fn rwo) (if unw? 1.0 rwo)))
                              wi  (double (if custom-wf? (weight-fn rwi) (if unw? 1.0 rwi)))]
                          (aset s-tgt out vo)
                          (aset s-w out (+ wo wi))
                          (recur (inc p) (inc q) (inc out)))
                        (< vo vi)
                        (let [rwo (if unw? 1 (aget o-w p))
                              wo  (double (if custom-wf? (weight-fn rwo) (if unw? 1.0 rwo)))]
                          (aset s-tgt out vo)
                          (aset s-w out wo)
                          (recur (inc p) q (inc out)))
                        :else
                        (let [rwi (if unw? 1 (aget i-w q))
                              wi  (double (if custom-wf? (weight-fn rwi) (if unw? 1.0 rwi)))]
                          (aset s-tgt out vi)
                          (aset s-w out wi)
                          (recur p (inc q) (inc out)))))
                    (< p hi-o)
                    (let [rwo (if unw? 1 (aget o-w p))
                          wo  (double (if custom-wf? (weight-fn rwo) (if unw? 1.0 rwo)))]
                      (aset s-tgt out (aget o-tgt p))
                      (aset s-w out wo)
                      (recur (inc p) q (inc out)))
                    (< q hi-i)
                    (let [rwi (if unw? 1 (aget i-w q))
                          wi  (double (if custom-wf? (weight-fn rwi) (if unw? 1.0 rwi)))]
                      (aset s-tgt out (aget i-tgt q))
                      (aset s-w out wi)
                      (recur p (inc q) (inc out))))))
              (recur (inc u)))))
        [n s-off s-tgt s-w]))))

(defn- shuffle-ints!
  [state #?(:clj ^ints arr :cljs arr) ^long n]
  (loop [i (dec n) st state]
    (if (pos? i)
      (let [[j st'] (rng/next-int st (inc i))
            j       (int j)
            vi      (aget arr i)]
        (aset arr i (aget arr j))
        (aset arr j vi)
        (recur (dec i) st'))
      st)))

(defn- csr-detect
  [g opts]
  (let [n (long (:n g))]
    (if (zero? n)
      (metrics/normalize-partition {})
      (let [max-iter   (long (get opts :max-iterations 100))
            custom-wf? (contains? opts :weight-fn)
            weight-fn  (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
            [_ #?(:clj ^ints off :cljs off)
             #?(:clj ^ints tgt :cljs tgt)
             #?(:clj ^doubles wts :cljs wts)] (csr-sym-loopless-arrays g weight-fn custom-wf?)
            unw?       (nil? wts)
            ns         (:nodes g)
            #?(:clj ^ints lbls :cljs lbls)       (csr/make-ints n)
            #?(:clj ^ints order :cljs order)     (csr/make-ints n)
            #?(:clj ^ints mark :cljs mark)       (csr/make-ints n)
            #?(:clj ^doubles scores :cljs scores) (csr/make-doubles n)
            #?(:clj ^ints touched :cljs touched) (csr/make-ints n)
            #?(:clj ^ints bests :cljs bests)     (csr/make-ints n)]
        (loop [i 0]
          (when (< i n)
            (aset lbls i (int i))
            (aset order i (int i))
            (recur (inc i))))
        (loop [iter 0 st (init-rng opts) stamp 1]
          (when (< iter max-iter)
            (let [st1 (shuffle-ints! st order n)
                  [changed? st2 stamp']
                  (loop [idx 0 ch? false s st1 stm stamp]
                    (if (< idx n)
                      (let [u  (aget order idx)
                            lo (aget off u)
                            hi (aget off (inc u))]
                        (if (= lo hi)
                          (recur (inc idx) ch? s stm)
                          (let [t-cnt
                                (loop [k lo tc 0]
                                  (if (< k hi)
                                    (let [v (aget tgt k)]
                                      (if (= v u)
                                        (recur (inc k) tc)
                                        (let [lv (aget lbls v)
                                              w  (if unw? 1.0 (aget wts k))]
                                          (if (= (aget mark lv) stm)
                                            (do
                                              (aset scores lv (+ (aget scores lv) w))
                                              (recur (inc k) tc))
                                            (do
                                              (aset mark lv (int stm))
                                              (aset scores lv w)
                                              (aset touched tc lv)
                                              (recur (inc k) (inc tc)))))))
                                    tc))]
                            (if (zero? t-cnt)
                              (recur (inc idx) ch? s (inc stm))
                              (let [max-sc (loop [ti 0 ms (aget scores (aget touched 0))]
                                             (if (< ti t-cnt)
                                               (let [sc (aget scores (aget touched ti))]
                                                 (recur (inc ti) (if (> sc ms) sc ms)))
                                               ms))
                                    thresh (- max-sc 1e-12)
                                    b-cnt  (loop [ti 0 bc 0]
                                             (if (< ti t-cnt)
                                               (let [l (aget touched ti)]
                                                 (if (>= (aget scores l) thresh)
                                                   (do
                                                     (aset bests bc l)
                                                     (recur (inc ti) (inc bc)))
                                                   (recur (inc ti) bc)))
                                               bc))
                                    cur     (aget lbls u)
                                    ;; Keep the current label when it is among the best (standard LPA stopping rule)
                                    cur-ok? (and (= (aget mark cur) stm) (>= (aget scores cur) thresh))
                                    [pick s'] (cond
                                               cur-ok?      [cur s]
                                               (= b-cnt 1)  [(aget bests 0) s]
                                               :else        (let [[bi s2] (rng/next-int s b-cnt)]
                                                              [(aget bests (int bi)) s2]))]
                                (aset lbls u (int pick))
                                (recur (inc idx) (or ch? (not= cur pick)) s' (inc stm)))))))
                      [ch? s stm]))]
              (when changed?
                (recur (inc iter) st2 (long stamp'))))))
        (metrics/normalize-partition
         (loop [i 0 m (transient {})]
           (if (< i n)
             (recur (inc i) (assoc! m (if (some? ns) (nth ns i) i) (long (aget lbls i))))
             (persistent! m))))))))

(defn- symmetric-weighted-adj
  [g weight-fn]
  (let [undir? (model/undirected? g)]
    (reduce-kv (fn [m u _]
                 (let [out-m (reduce-kv (fn [acc v w]
                                          (if (= u v) acc (assoc acc v (weight-fn w))))
                                        {}
                                        (get-in g [:out-edges u]))
                       full  (if undir?
                               out-m
                               (reduce-kv (fn [acc v w]
                                            (if (= u v) acc (update acc v (fnil + 0.0) (weight-fn w))))
                                          out-m
                                          (get-in g [:in-edges u])))]
                   (assoc m u full)))
               {}
               (:nodes g))))

(defn detect
  "Detects communities using asynchronous randomized Label Propagation.

   `opts` (optional map):
   - `:max-iterations` — default `100`
   - `:seed`           — optional integer seed for reproducible node ordering
   - `:weight-fn`      — numeric edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`.
   Time complexity: O(k * E)."
  ([g] (detect g {}))
  ([g opts]
   (if (csr/csr? g)
     (csr-detect g opts)
     (let [nodes (vec (keys (:nodes g)))]
       (if (empty? nodes)
         (metrics/normalize-partition {})
         (let [max-iter  (get opts :max-iterations 100)
               weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
               adj       (symmetric-weighted-adj g weight-fn)
               init-lbls (zipmap nodes (range))]
           (loop [iter 0
                  lbls init-lbls
                  st   (init-rng opts)]
             (if (>= iter max-iter)
               (metrics/normalize-partition lbls)
               (let [[order st1] (rng/shuffle st nodes)
                     [lbls' changed? st2]
                     (reduce (fn [[lm ch? s] u]
                               (let [nbrs (get adj u)]
                                 (if (empty? nbrs)
                                   [lm ch? s]
                                   (let [scores (reduce-kv (fn [sc v w]
                                                             (update sc (get lm v) (fnil + 0.0) w))
                                                           {}
                                                           nbrs)
                                         max-sc (reduce max (vals scores))
                                         bests  (vec (keep (fn [[l v]] (when (>= v (- max-sc 1e-12)) l)) scores))
                                         cur    (get lm u)
                                         [pick s'] (cond
                                                    (some #(= cur %) bests) [cur s]
                                                    (= 1 (count bests))     [(first bests) s]
                                                    :else                   (rng/rand-nth s bests))]
                                     [(assoc lm u pick) (or ch? (not= cur pick)) s']))))
                             [lbls false st1]
                             order)]
                 (if-not changed?
                   (metrics/normalize-partition lbls')
                   (recur (inc iter) lbls' st2)))))))))))

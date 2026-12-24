(ns jaal.link-prediction
  "Local link prediction and vertex similarity indices (aligned with
   `org.jgrapht.alg.linkprediction`), with zero-allocation two-pointer sorted-slice
   fast paths on `jaal.csr/CSRGraph` and full support for `jaal.model/Graph`:

   - `common-neighbors`: |N(u) ∩ N(v)|
   - `jaccard`: |N(u) ∩ N(v)| / |N(u) ∪ N(v)|
   - `adamic-adar`: Σ_{w ∈ N(u)∩N(v)} 1 / ln(deg(w))
   - `resource-allocation`: Σ_{w ∈ N(u)∩N(v)} 1 / deg(w)
   - `preferential-attachment`: deg(u) * deg(v)
   - `salton` (alias `cosine`): |N(u) ∩ N(v)| / sqrt(deg(u) * deg(v))
   - `sorensen`: 2 * |N(u) ∩ N(v)| / (deg(u) + deg(v))
   - `hub-promoted`: |N(u) ∩ N(v)| / min(deg(u), deg(v))
   - `hub-depressed`: |N(u) ∩ N(v)| / max(deg(u), deg(v))
   - `leicht-holme-newman`: |N(u) ∩ N(v)| / (deg(u) * deg(v))
   - Batch helpers: `score-pairs` and `predict-links`

   All indices operate on outgoing neighborhoods (all incident neighbors on
   undirected graphs; out-neighbors on directed graphs), matching JGraphT."
  (:require [clojure.math :as math]
            [jaal.csr :as csr]
            [jaal.model :as model]))

;; =============================================================================
;; Primitive CSR & Persistent Graph Core Helpers
;; =============================================================================

(defn- csr-common-sum-idx
  "Two-pointer merge over sorted CSR neighbor slices of dense indices `u` and `v`,
   summing `mode` (`:adamic-adar` or `:resource-allocation`) over every shared
   neighbor `w` with zero allocations. O(deg(u) + deg(v))."
  ^double [g ^long u ^long v mode]
  (let [#?(:clj ^ints off :cljs off) (:out-offsets g)
        #?(:clj ^ints tgt :cljs tgt) (:out-targets g)
        hi-u (aget off (inc u))
        hi-v (aget off (inc v))
        aa?  (= mode :adamic-adar)]
    (loop [i (aget off u) j (aget off v) acc 0.0]
      (if (and (< i hi-u) (< j hi-v))
        (let [tu (aget tgt i)
              tv (aget tgt j)]
          (cond
            (= tu tv)
            (let [dw (- (aget off (inc tu)) (aget off tu))]
              (if aa?
                (recur (inc i) (inc j)
                       (if (>= dw 2) (+ acc (/ 1.0 (math/log (double dw)))) acc))
                (recur (inc i) (inc j)
                       (if (pos? dw) (+ acc (/ 1.0 (double dw))) acc))))

            (< tu tv) (recur (inc i) j acc)
            :else     (recur i (inc j) acc)))
        acc))))

(defn- graph-cn-count
  ^long [g u v]
  (let [nu (get-in g [:out-edges u])
        nv (get-in g [:out-edges v])]
    (if (or (empty? nu) (empty? nv))
      0
      (let [[small big] (if (<= (count nu) (count nv)) [nu nv] [nv nu])]
        (reduce-kv (fn [c w _] (if (contains? big w) (inc c) c)) 0 small)))))

(defn- graph-common-sum
  ^double [g u v mode]
  (let [out (:out-edges g)
        nu  (get out u)
        nv  (get out v)
        aa? (= mode :adamic-adar)]
    (if (or (empty? nu) (empty? nv))
      0.0
      (let [[small big] (if (<= (count nu) (count nv)) [nu nv] [nv nu])]
        (reduce-kv
         (fn [acc w _]
           (if (contains? big w)
             (let [dw (count (get out w))]
               (if aa?
                 (if (>= dw 2) (+ acc (/ 1.0 (math/log (double dw)))) acc)
                 (if (pos? dw) (+ acc (/ 1.0 (double dw))) acc)))
             acc))
         0.0
         small)))))

(defn- pair-stats
  "Returns `[cn deg-u deg-v present?]` for `(u, v)` on either `CSRGraph` or `Graph`."
  [g u v]
  (if (csr/csr? g)
    (let [ui (csr/node->idx g u)
          vi (csr/node->idx g v)]
      (if (and (some? ui) (some? vi))
        [(csr/common-neighbor-count-idx g ui vi)
         (csr/out-degree-idx g ui)
         (csr/out-degree-idx g vi)
         true]
        [0 0 0 false]))
    (if (and (model/has-node? g u) (model/has-node? g v))
      [(graph-cn-count g u v)
       (model/out-degree g u)
       (model/out-degree g v)
       true]
      [0 0 0 false])))

;; =============================================================================
;; Local Link Prediction Indices
;; =============================================================================

(defn common-neighbors
  "Returns the number of common outgoing neighbors `|N(u) ∩ N(v)|` as an integer.
   Returns `0` if either node is absent. O(deg(u) + deg(v)) on `CSRGraph`."
  [g u v]
  (if (csr/csr? g)
    (csr/common-neighbor-count g u v)
    (if (and (model/has-node? g u) (model/has-node? g v))
      (graph-cn-count g u v)
      0)))

(defn jaccard
  "Computes the Jaccard coefficient `|N(u) ∩ N(v)| / |N(u) ∪ N(v)|` in `[0.0, 1.0]`.
   Returns `1.0` when `u == v` (and present in `g`), or `0.0` when either node
   is absent or both neighborhoods are empty. O(deg(u) + deg(v)) on `CSRGraph`."
  [g u v]
  (let [[cn du dv present?] (pair-stats g u v)]
    (cond
      (not present?) 0.0
      (= u v)        1.0
      :else
      (let [uni (- (+ du dv) cn)]
        (if (pos? uni)
          (/ (double cn) (double uni))
          0.0)))))

(defn adamic-adar
  "Computes the Adamic-Adar index `Σ_{w ∈ N(u)∩N(v)} 1 / ln(deg(w))`
   (skipping any shared neighbor with `deg(w) < 2`).
   Returns `0.0` if either node is absent or no qualifying common neighbors exist.
   O(deg(u) + deg(v)) with zero allocations on `CSRGraph`."
  [g u v]
  (if (csr/csr? g)
    (let [ui (csr/node->idx g u)
          vi (csr/node->idx g v)]
      (if (and (some? ui) (some? vi))
        (csr-common-sum-idx g ui vi :adamic-adar)
        0.0))
    (if (and (model/has-node? g u) (model/has-node? g v))
      (graph-common-sum g u v :adamic-adar)
      0.0)))

(defn resource-allocation
  "Computes the Resource Allocation index `Σ_{w ∈ N(u)∩N(v)} 1 / deg(w)`.
   Returns `0.0` if either node is absent or no common neighbors exist.
   O(deg(u) + deg(v)) with zero allocations on `CSRGraph`."
  [g u v]
  (if (csr/csr? g)
    (let [ui (csr/node->idx g u)
          vi (csr/node->idx g v)]
      (if (and (some? ui) (some? vi))
        (csr-common-sum-idx g ui vi :resource-allocation)
        0.0))
    (if (and (model/has-node? g u) (model/has-node? g v))
      (graph-common-sum g u v :resource-allocation)
      0.0)))

(defn preferential-attachment
  "Computes the Preferential Attachment score `deg(u) * deg(v)` as an integer.
   Returns `0` if either node is absent. O(1)."
  [g u v]
  (if (csr/csr? g)
    (* (long (csr/out-degree g u)) (long (csr/out-degree g v)))
    (* (long (model/out-degree g u)) (long (model/out-degree g v)))))

(defn salton
  "Computes the Salton (Cosine) index `|N(u) ∩ N(v)| / sqrt(deg(u) * deg(v))`
   in `[0.0, 1.0]`. Returns `0.0` if either node has degree 0 or is absent."
  [g u v]
  (let [[cn du dv present?] (pair-stats g u v)
        prod (* (long du) (long dv))]
    (if (and present? (pos? prod))
      (/ (double cn) (math/sqrt (double prod)))
      0.0)))

(def ^{:arglists '([g u v])} cosine
  "Alias for `salton` (Cosine similarity index)."
  salton)

(defn sorensen
  "Computes the Sørensen (Dice) index `2 * |N(u) ∩ N(v)| / (deg(u) + deg(v))`
   in `[0.0, 1.0]`. Returns `0.0` if both degrees are 0 or either node is absent."
  [g u v]
  (let [[cn du dv present?] (pair-stats g u v)
        denom (+ (long du) (long dv))]
    (if (and present? (pos? denom))
      (/ (* 2.0 (double cn)) (double denom))
      0.0)))

(defn hub-promoted
  "Computes the Hub Promoted Index (HPI) `|N(u) ∩ N(v)| / min(deg(u), deg(v))`
   in `[0.0, 1.0]`. Returns `0.0` if either node has degree 0 or is absent."
  [g u v]
  (let [[cn du dv present?] (pair-stats g u v)
        denom (min (long du) (long dv))]
    (if (and present? (pos? denom))
      (/ (double cn) (double denom))
      0.0)))

(defn hub-depressed
  "Computes the Hub Depressed Index (HDI) `|N(u) ∩ N(v)| / max(deg(u), deg(v))`
   in `[0.0, 1.0]`. Returns `0.0` if both degrees are 0 or either node is absent."
  [g u v]
  (let [[cn du dv present?] (pair-stats g u v)
        denom (max (long du) (long dv))]
    (if (and present? (pos? denom))
      (/ (double cn) (double denom))
      0.0)))

(defn leicht-holme-newman
  "Computes the Leicht-Holme-Newman (LHN1) index `|N(u) ∩ N(v)| / (deg(u) * deg(v))`.
   Returns `0.0` if either node has degree 0 or is absent."
  [g u v]
  (let [[cn du dv present?] (pair-stats g u v)
        prod (* (long du) (long dv))]
    (if (and present? (pos? prod))
      (/ (double cn) (double prod))
      0.0)))

;; =============================================================================
;; Metric Resolution & Batch Prediction
;; =============================================================================

(def ^:private metric-fns
  {:common-neighbors        common-neighbors
   :jaccard                 jaccard
   :adamic-adar             adamic-adar
   :resource-allocation     resource-allocation
   :preferential-attachment preferential-attachment
   :salton                  salton
   :cosine                  salton
   :sorensen                sorensen
   :hub-promoted            hub-promoted
   :hub-depressed           hub-depressed
   :leicht-holme-newman     leicht-holme-newman})

(defn- resolve-metric
  [metric]
  (cond
    (fn? metric) metric
    (contains? metric-fns metric) (get metric-fns metric)
    :else (throw (ex-info (str "Unknown link prediction metric: " (pr-str metric))
                          {:metric metric :supported (set (keys metric-fns))}))))

(defn- csr-score-idx
  "Fast dense-index dispatch for built-in keyword metrics on `CSRGraph`."
  ^double [g metric ^long ui ^long vi]
  (case metric
    :common-neighbors        (double (csr/common-neighbor-count-idx g ui vi))
    :preferential-attachment (double (* (csr/out-degree-idx g ui) (csr/out-degree-idx g vi)))
    :adamic-adar             (csr-common-sum-idx g ui vi :adamic-adar)
    :resource-allocation     (csr-common-sum-idx g ui vi :resource-allocation)
    :jaccard
    (if (= ui vi)
      1.0
      (let [cn  (csr/common-neighbor-count-idx g ui vi)
            uni (- (+ (csr/out-degree-idx g ui) (csr/out-degree-idx g vi)) cn)]
        (if (pos? uni) (/ (double cn) (double uni)) 0.0)))
    (:salton :cosine)
    (let [prod (* (csr/out-degree-idx g ui) (csr/out-degree-idx g vi))]
      (if (pos? prod)
        (/ (double (csr/common-neighbor-count-idx g ui vi)) (math/sqrt (double prod)))
        0.0))
    :sorensen
    (let [denom (+ (csr/out-degree-idx g ui) (csr/out-degree-idx g vi))]
      (if (pos? denom)
        (/ (* 2.0 (double (csr/common-neighbor-count-idx g ui vi))) (double denom))
        0.0))
    :hub-promoted
    (let [denom (min (csr/out-degree-idx g ui) (csr/out-degree-idx g vi))]
      (if (pos? denom)
        (/ (double (csr/common-neighbor-count-idx g ui vi)) (double denom))
        0.0))
    :hub-depressed
    (let [denom (max (csr/out-degree-idx g ui) (csr/out-degree-idx g vi))]
      (if (pos? denom)
        (/ (double (csr/common-neighbor-count-idx g ui vi)) (double denom))
        0.0))
    :leicht-holme-newman
    (let [prod (* (csr/out-degree-idx g ui) (csr/out-degree-idx g vi))]
      (if (pos? prod)
        (/ (double (csr/common-neighbor-count-idx g ui vi)) (double prod))
        0.0))))

(defn score-pairs
  "Scores a sequence of `[u v]` node pairs in `g` using `metric` (a built-in
   metric keyword or `(fn [g u v] score)`).

   Returns a vector of `{:from u :to v :score s}` maps in input order."
  [g metric pairs]
  (let [mfn (resolve-metric metric)]
    (if (and (csr/csr? g) (keyword? metric))
      (let [int-metric? (contains? #{:common-neighbors :preferential-attachment} metric)]
        (mapv (fn [[u v]]
                (let [ui (csr/node->idx g u)
                      vi (csr/node->idx g v)
                      sc (if (and (some? ui) (some? vi))
                           (let [d (csr-score-idx g metric ui vi)]
                             (if int-metric? (long d) d))
                           (if int-metric? 0 0.0))]
                  {:from u :to v :score sc}))
              pairs))
      (mapv (fn [[u v]] {:from u :to v :score (mfn g u v)}) pairs))))

(defn- csr-candidate-scores
  [g metric mfn candidates min-score]
  (let [n      (long (:n g))
        undir? (csr/undirected? g)
        ns     (:nodes g)
        kw?    (keyword? metric)
        int-m? (and kw? (contains? #{:common-neighbors :preferential-attachment} metric))
        score-fn (if kw?
                   (fn [^long u ^long v]
                     (let [d (csr-score-idx g metric u v)]
                       (if int-m? (long d) d)))
                   (fn [^long u ^long v]
                     (mfn g (if (some? ns) (nth ns u) u) (if (some? ns) (nth ns v) v))))
        keep? (if (some? min-score)
                (let [ms (double min-score)] (fn [s] (>= (double s) ms)))
                (constantly true))]
    (if (= candidates :two-hop)
      ;; Generate only non-adjacent pairs sharing >= 1 common outgoing neighbor
      (let [bi (if undir? g (csr/ensure-bidirectional g))
            #?(:clj ^ints o-off :cljs o-off) (:out-offsets bi)
            #?(:clj ^ints o-tgt :cljs o-tgt) (:out-targets bi)
            #?(:clj ^ints i-off :cljs i-off) (:in-offsets bi)
            #?(:clj ^ints i-tgt :cljs i-tgt) (:in-targets bi)
            #?(:clj ^ints mark :cljs mark)   (csr/make-ints n)]
        (loop [u 0 acc (transient [])]
          (if (< u n)
            (let [stm  (inc u)
                  u-id (if (some? ns) (nth ns u) u)
                  lo-u (aget o-off u)
                  hi-u (aget o-off (inc u))
                  acc' (loop [k lo-u a acc]
                         (if (< k hi-u)
                           (let [w    (aget o-tgt k)
                                 ilo  (aget i-off w)
                                 ihi  (aget i-off (inc w))
                                 a'   (loop [j ilo out a]
                                        (if (< j ihi)
                                          (let [v (aget i-tgt j)]
                                            (if (and (not= v u)
                                                     (or (not undir?) (> v u))
                                                     (not= (aget mark v) stm))
                                              (do
                                                (aset mark v (int stm))
                                                (if (csr/has-edge-idx? bi u v)
                                                  (recur (inc j) out)
                                                  (let [sc (score-fn u v)]
                                                    (recur (inc j)
                                                           (if (keep? sc)
                                                             (conj! out {:from u-id
                                                                         :to (if (some? ns) (nth ns v) v)
                                                                         :score sc})
                                                             out)))))
                                              (recur (inc j) out)))
                                          out))]
                             (recur (inc k) a'))
                           a))]
              (recur (inc u) acc'))
            (persistent! acc))))
      ;; All non-adjacent pairs
      (loop [u 0 acc (transient [])]
        (if (< u n)
          (let [u-id (if (some? ns) (nth ns u) u)
                v0   (if undir? (inc u) 0)
                acc' (loop [v v0 a acc]
                       (if (< v n)
                         (if (or (= u v) (csr/has-edge-idx? g u v))
                           (recur (inc v) a)
                           (let [sc (score-fn u v)]
                             (recur (inc v)
                                    (if (keep? sc)
                                      (conj! a {:from u-id
                                                :to (if (some? ns) (nth ns v) v)
                                                :score sc})
                                      a))))
                         a))]
            (recur (inc u) acc'))
          (persistent! acc))))))

(defn- graph-candidate-scores
  [g mfn candidates min-score]
  (let [nodes  (vec (keys (:nodes g)))
        n      (count nodes)
        undir? (model/undirected? g)
        out    (:out-edges g)
        in     (:in-edges g)
        keep?  (if (some? min-score)
                 (let [ms (double min-score)] (fn [s] (>= (double s) ms)))
                 (constantly true))]
    (if (= candidates :two-hop)
      (let [node->i (zipmap nodes (range))]
        (loop [i 0 acc (transient [])]
          (if (< i n)
            (let [u    (nth nodes i)
                  unbr (get out u)
                  cands (reduce-kv
                         (fn [s w _]
                           (reduce-kv
                            (fn [s2 v _]
                              (if (and (not= v u)
                                       (not (contains? unbr v))
                                       (or (not undir?) (> (long (get node->i v)) i)))
                                (conj! s2 v)
                                s2))
                            s
                            (if undir? (get out w) (get in w))))
                         (transient #{})
                         unbr)
                  acc' (reduce (fn [a v]
                                 (let [sc (mfn g u v)]
                                   (if (keep? sc)
                                     (conj! a {:from u :to v :score sc})
                                     a)))
                               acc
                               (persistent! cands))]
              (recur (inc i) acc'))
            (persistent! acc))))
      (loop [i 0 acc (transient [])]
        (if (< i n)
          (let [u    (nth nodes i)
                j0   (if undir? (inc i) 0)
                acc' (loop [j j0 a acc]
                       (if (< j n)
                         (let [v (nth nodes j)]
                           (if (or (= u v) (model/has-edge? g u v))
                             (recur (inc j) a)
                             (let [sc (mfn g u v)]
                               (recur (inc j)
                                      (if (keep? sc)
                                        (conj! a {:from u :to v :score sc})
                                        a)))))
                         a))]
            (recur (inc i) acc'))
          (persistent! acc))))))

(defn predict-links
  "Scores and ranks candidate non-edges in `g` by descending predicted link score.

   `opts` (optional map):
   - `:metric`     — built-in metric keyword (default `:adamic-adar`) or `(fn [g u v] score)`
   - `:pairs`      — optional explicit sequence of `[u v]` pairs to score instead of
                     auto-generating non-edges
   - `:candidates` — `:all` (default: all non-adjacent pairs) or `:two-hop` (only
                     non-adjacent pairs sharing at least one common neighbor; much
                     faster on large sparse graphs for common-neighbor indices)
   - `:min-score`  — optional minimum score filter (inclusive)
   - `:top-k`      — optional maximum number of top-ranked predictions to return

   Returns a vector of `{:from u :to v :score s}` maps sorted descending by `:score`."
  ([g] (predict-links g {}))
  ([g opts]
   (let [metric     (get opts :metric :adamic-adar)
         mfn        (resolve-metric metric)
         candidates (get opts :candidates :all)
         min-score  (:min-score opts)
         top-k      (:top-k opts)
         _          (when-not (contains? #{:all :two-hop} candidates)
                      (throw (ex-info (str "Expected :candidates :all or :two-hop, got: " (pr-str candidates))
                                      {:candidates candidates})))
         _          (when (and (some? top-k) (not (and (integer? top-k) (>= top-k 0))))
                      (throw (ex-info (str "Expected non-negative integer :top-k, got: " (pr-str top-k))
                                      {:top-k top-k})))
         scored     (if-let [pairs (:pairs opts)]
                      (let [raw (score-pairs g metric pairs)]
                        (if (some? min-score)
                          (let [ms (double min-score)]
                            (filterv #(>= (double (:score %)) ms) raw))
                          raw))
                      (if (csr/csr? g)
                        (csr-candidate-scores g metric mfn candidates min-score)
                        (graph-candidate-scores g mfn candidates min-score)))
         ranked     (vec (sort-by :score #(compare %2 %1) scored))]
     (if (some? top-k)
       (subvec ranked 0 (min (long top-k) (count ranked)))
       ranked))))

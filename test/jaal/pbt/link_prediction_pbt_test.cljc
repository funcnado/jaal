(ns jaal.pbt.link-prediction-pbt-test
  "Property-based tests for `jaal.link-prediction`: exact `Graph` vs `CSRGraph`
   parity across all 10 indices, algebraic bounds/identities, symmetry, and
   `:two-hop` candidate completeness."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.link-prediction :as lp]
            [jaal.pbt.generators :as g]))

(defn- approx=
  [a b]
  (<= (abs (- (double a) (double b))) 1e-9))

(defspec link-prediction-csr-matches-graph-all-metrics 80
  (prop/for-all [gr g/gen-graph]
    (let [c  (csr/from-graph gr)
          ns (vec (jaal/nodes gr))]
      (every?
       (fn [u]
         (every?
          (fn [v]
            (and (= (lp/common-neighbors gr u v) (lp/common-neighbors c u v))
                 (= (lp/preferential-attachment gr u v) (lp/preferential-attachment c u v))
                 (approx= (lp/jaccard gr u v) (lp/jaccard c u v))
                 (approx= (lp/adamic-adar gr u v) (lp/adamic-adar c u v))
                 (approx= (lp/resource-allocation gr u v) (lp/resource-allocation c u v))
                 (approx= (lp/salton gr u v) (lp/salton c u v))
                 (approx= (lp/sorensen gr u v) (lp/sorensen c u v))
                 (approx= (lp/hub-promoted gr u v) (lp/hub-promoted c u v))
                 (approx= (lp/hub-depressed gr u v) (lp/hub-depressed c u v))
                 (approx= (lp/leicht-holme-newman gr u v) (lp/leicht-holme-newman c u v))))
          ns))
       ns))))

(defspec link-prediction-bounds-symmetry-and-identities 80
  (prop/for-all [gr g/gen-undirected-graph]
    (let [c  (csr/from-graph gr)
          ns (vec (jaal/nodes gr))]
      (every?
       (fn [u]
         (every?
          (fn [v]
            (let [j   (lp/jaccard c u v)
                  sal (lp/salton c u v)
                  sor (lp/sorensen c u v)
                  hpi (lp/hub-promoted c u v)
                  hdi (lp/hub-depressed c u v)
                  aa  (lp/adamic-adar c u v)
                  ra  (lp/resource-allocation c u v)]
              (and (<= 0.0 j 1.0)
                   (<= 0.0 sal (+ 1.0 1e-9))
                   (<= 0.0 sor (+ 1.0 1e-9))
                   (<= 0.0 hdi (+ hpi 1e-9))
                   (<= hpi (+ 1.0 1e-9))
                   (>= aa 0.0)
                   (>= ra 0.0)
                   ;; Symmetry
                   (approx= j (lp/jaccard c v u))
                   (approx= aa (lp/adamic-adar c v u))
                   (approx= ra (lp/resource-allocation c v u))
                   ;; Dice-Jaccard identity for distinct nodes: sorensen = 2*J / (1 + J)
                   (if (not= u v)
                     (approx= sor (/ (* 2.0 j) (+ 1.0 j)))
                     true))))
          ns))
       ns))))

(defspec two-hop-candidates-capture-all-positive-common-neighbor-pairs 80
  (prop/for-all [gr g/gen-graph]
    (let [c     (csr/from-graph gr)
          all-p (lp/predict-links c {:metric :common-neighbors :candidates :all :min-score 1})
          hop-p (lp/predict-links c {:metric :common-neighbors :candidates :two-hop :min-score 1})
          norm  (fn [xs]
                  (set (map (fn [{:keys [from to score]}]
                              [(if (csr/undirected? c) #{from to} [from to]) score])
                            xs)))]
      (= (norm all-p) (norm hop-p)))))

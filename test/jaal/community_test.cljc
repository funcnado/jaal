(ns jaal.community-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.community :as comm]
            [jaal.core :as jaal]
            [jaal.csr]
            [jaal.generator.classic :as classic]
            [jaal.generator.random :as random]
            [jaal.property :as prop]
            [jaal.transform :as tx]))

(defn- close?
  ([a b] (close? a b 1e-5))
  ([a b eps] (< (abs (- (double a) (double b))) eps)))

;; =============================================================================
;; Community Metrics & Partition Helpers
;; =============================================================================

(deftest community-metrics-and-helpers-test
  (testing "triangles, clustering, transitivity, density"
    (let [k4 (classic/complete 4)
          s5 (classic/star 5)]
      (is (= 4 (comm/count-triangles k4)))
      (is (= {0 3 1 3 2 3 3 3} (comm/triangles-per-node k4)))
      (is (close? 1.0 (comm/clustering-coefficient k4 0)))
      (is (close? 1.0 (comm/average-clustering-coefficient k4)))
      (is (close? 1.0 (comm/transitivity k4)))
      (is (close? 1.0 (comm/density k4)))
      (is (= 0 (comm/count-triangles s5)))
      (is (close? 0.0 (comm/clustering-coefficient s5 0)))
      (is (close? 0.0 (comm/transitivity s5)))
      (is (close? 0.0 (comm/density (jaal/undirected))))
      (is (close? 0.0 (comm/clustering-coefficient k4 :missing)))))

  (testing "modularity, NMI, community-density, and partition helpers"
    (let [bar   (classic/barbell 5 0)
          truth (comm/normalize-partition
                 (merge (zipmap (range 5) (repeat :left))
                        (zipmap (range 5 10) (repeat :right))))
          one   (comm/normalize-partition (zipmap (range 10) (repeat 0)))
          dir-g (jaal/from-edges :directed [[0 1] [1 0] [2 3] [3 2] [1 2]])]
      ;; True 2-clique barbell partition has high modularity; single community has 0.0
      (is (> (comm/modularity bar truth) 0.4))
      (is (close? 0.0 (comm/modularity bar one)))
      (is (> (comm/modularity dir-g {0 0 1 0 2 1 3 1}) 0.2))
      ;; Community density of each K5 inside barbell is 1.0
      (is (close? 1.0 (comm/community-density bar #{0 1 2 3 4})))
      (is (close? 1.0 (comm/average-community-density bar truth)))
      ;; NMI = 1.0 for identical / label-permuted partitions
      (is (close? 1.0 (comm/nmi truth truth)))
      (is (close? 1.0 (comm/nmi truth (zipmap (range 10) (concat (repeat 5 :x) (repeat 5 :y))))))
      ;; Partition helpers
      (is (= (comm/for-node truth 0) (comm/for-node truth 4)))
      (is (not= (comm/for-node truth 0) (comm/for-node truth 5)))
      (is (= 5 (count (comm/nodes-in truth (comm/for-node truth 0)))))
      (is (= {0 5 1 5} (comm/sizes truth)))
      (is (= 5 (count (comm/largest truth))))
      (let [merged (comm/merge-communities truth 0 1)]
        (is (= 1 (:num-communities merged)))
        (is (= 10 (count (comm/largest merged))))))))

;; =============================================================================
;; All 9 Community Detection Algorithms on Barbell & SBM Benchmarks
;; =============================================================================

(deftest global-community-detectors-on-barbell-test
  (let [bar   (classic/barbell 5 0)
        truth (merge (zipmap (range 5) (repeat 0))
                     (zipmap (range 5 10) (repeat 1)))]
    (testing "Label Propagation recovers barbell cliques & respects :seed"
      (let [r1 (comm/label-propagation bar {:seed 42})
            r2 (comm/label-propagation bar {:seed 42})]
        (is (= r1 r2))
        (is (= 2 (:num-communities r1)))
        (is (close? 1.0 (comm/nmi r1 truth)))))

    (testing "Louvain & hierarchical Louvain recover barbell cliques"
      (let [h (comm/louvain-hierarchical bar {:seed 42})
            r (comm/louvain bar {:seed 42})]
        (is (pos? (count (:levels h))))
        (is (= 2 (:num-communities r)))
        (is (close? 1.0 (comm/nmi r truth)))))

    (testing "Leiden & hierarchical Leiden recover connected barbell cliques"
      (let [h (comm/leiden-hierarchical bar {:seed 42})
            r (comm/leiden bar {:seed 42})]
        (is (pos? (count (:levels h))))
        (is (= 2 (:num-communities r)))
        (is (close? 1.0 (comm/nmi r truth)))
        (doseq [c-nodes (vals (:communities r))]
          (is (prop/connected? (tx/subgraph bar c-nodes))))))

    (testing "Walktrap & hierarchical Walktrap recover barbell cliques"
      (let [h (comm/walktrap-hierarchical bar {:walk-length 4})
            r (comm/walktrap bar {:walk-length 4})
            t (comm/walktrap bar {:target-communities 2})]
        (is (= 10 (count (:levels h))))
        (is (= 2 (:num-communities r) (:num-communities t)))
        (is (close? 1.0 (comm/nmi r truth)))
        (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                              #"walk-length"
                              (comm/walktrap bar {:walk-length 0})))))

    (testing "Infomap recovers barbell cliques with positive code-length"
      (let [r (comm/infomap bar {:seed 42})]
        (is (= 2 (:num-communities r)))
        (is (close? 1.0 (comm/nmi r truth)))
        (is (pos? (:code-length r)))))

    (testing "Girvan-Newman cuts the barbell bridge first to recover cliques"
      (let [h (comm/girvan-newman-hierarchical bar)
            r (comm/girvan-newman bar)
            t (comm/girvan-newman bar {:target-communities 2})]
        (is (>= (count (:levels h)) 2))
        (is (= 2 (:num-communities r) (:num-communities t)))
        (is (close? 1.0 (comm/nmi r truth)))))

    (testing "Fluid Communities finds exact k=2 communities"
      (let [r (comm/fluid-communities bar {:k 2 :seed 42})]
        (is (= 2 (:num-communities r)))
        (is (close? 1.0 (comm/nmi r truth)))
        (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                              #":k"
                              (comm/fluid-communities bar {:k 0})))))

    (testing "empty and single-node graphs across detectors"
      (doseq [f [comm/label-propagation comm/louvain comm/leiden
                 comm/walktrap comm/infomap comm/girvan-newman comm/fluid-communities]]
        (is (= 0 (:num-communities (f (jaal/undirected)))))
        (is (= 1 (:num-communities (f (jaal/add-node (jaal/undirected) :a)))))))))

(deftest overlapping-and-local-community-test
  (testing "Clique Percolation detects overlapping communities sharing a bridge vertex"
    ;; Two K4 cliques {0,1,2,3} and {3,4,5,6} overlapping at vertex 3
    (let [g    (jaal/from-edges :undirected
                                [[0 1] [0 2] [0 3] [1 2] [1 3] [2 3]
                                 [3 4] [3 5] [3 6] [4 5] [4 6] [5 6]])
          ov   (comm/clique-percolation g {:k 3})
          part (comm/overlapping->partition ov)]
      (is (= 2 (:num-communities ov)))
      (is (= #{#{0 1 2 3} #{3 4 5 6}} (set (vals (:communities ov)))))
      ;; Shared node 3 belongs to BOTH communities!
      (is (= 2 (count (get-in ov [:memberships 3]))))
      (is (= 7 (count (:assignments part))))
      (is (= 0 (:num-communities (comm/clique-percolation (classic/path 5) {:k 3}))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"undirected"
                            (comm/clique-percolation (jaal/directed))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":k"
                            (comm/clique-percolation g {:k 1})))))

  (testing "Local Community recovers the seeded clique in a barbell without leaking"
    (let [bar (classic/barbell 5 0)
          c0  (comm/local-community bar [0])
          c9  (comm/local-community bar [9])]
      (is (= #{0 1 2 3 4} c0))
      (is (= #{5 6 7 8 9} c9))
      (is (= #{} (comm/local-community bar [:missing])))
      (is (= #{0} (comm/local-community bar [0] {:max-iterations 0})))
      (is (= #{:solo} (comm/local-community (jaal/add-node (jaal/undirected) :solo) [:solo])))
      ;; Directed graph with self-loop & incoming/outgoing edges
      (let [dg (-> (jaal/directed)
                   (jaal/add-edge :a :b 1)
                   (jaal/add-edge :b :c 1)
                   (jaal/add-edge :c :a 1)
                   (jaal/add-edge :a :a 5)
                   (jaal/add-edge :c :d 0.1)
                   (jaal/add-edge :d :e 10.0))]
        (is (= #{:a :b :c} (comm/local-community dg [:a] {:alpha 1.5}))))
      ;; Seed + pruning case: bridge node pulls in tight K4 then gets pruned when alpha favors tight clique
      (let [prune-g (jaal/from-edges :undirected
                                     [[:s :x] [:x :a] [:x :b]
                                      [:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:c :d]
                                      [:s :a] [:s :b] [:s :c] [:s :d]
                                      [:x :z1] [:x :z2] [:x :z3] [:x :z4]])]
        (is (contains? (comm/local-community prune-g [:s] {:alpha 1.0}) :s)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":alpha"
                            (comm/local-community bar [0] {:alpha 0})))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":max-iterations"
                            (comm/local-community bar [0] {:max-iterations -1}))))))

(deftest sbm-community-recovery-test
  (testing "Louvain and Leiden accurately recover strong 3-block SBM communities"
    (let [{:keys [graph communities]} (random/sbm-with-labels 24 3 0.9 0.02 {:seed 7})
          r-louv (comm/louvain graph {:seed 1})
          r-leid (comm/leiden graph {:seed 1})]
      (is (> (comm/nmi r-louv communities) 0.85))
      (is (> (comm/nmi r-leid communities) 0.85)))))

(deftest leiden-quality-and-option-validation-test
  (testing "Leiden modularity is not materially below Louvain on noisy planted partitions"
    (doseq [seed [1 2 3]]
      (let [{:keys [graph]} (random/sbm-with-labels 120 4 0.3 0.03 {:seed seed})
            q-louv (comm/modularity graph (comm/louvain graph {:seed seed}))
            q-leid (comm/modularity graph (comm/leiden graph {:seed seed}))]
        (is (>= q-leid (- q-louv 0.05))
            (str "seed " seed ": leiden " q-leid " vs louvain " q-louv)))))
  (testing "Leiden rejects non-positive :min-gain"
    (let [g (classic/complete 4)]
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (comm/leiden g {:min-gain 0})))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (comm/leiden g {:min-gain -1e-3}))))))

(deftest infomap-csr-and-weights-test
  (let [g (jaal/from-edges :undirected
                           [[0 1] [1 2] [0 2] [3 4] [4 5] [3 5] [2 3]])]
    (testing "CSR input yields the same partition as the map graph"
      (let [c (jaal.csr/from-graph g)
            a (comm/infomap g {:seed 3})
            b (comm/infomap c {:seed 3})]
        (is (= 6 (count (:assignments b))))
        (is (= (:num-communities a) (:num-communities b)))))
    (testing "edge weights influence the flow without breaking the partition"
      (let [w (jaal/from-edges :undirected
                               [[0 1 5] [1 2 5] [0 2 5] [3 4 5] [4 5 5] [3 5 5] [2 3 0.1]])
            r (comm/infomap w {:seed 3})]
        (is (= 2 (:num-communities r)))
        (is (= (get (:assignments r) 0) (get (:assignments r) 2)))
        (is (not= (get (:assignments r) 0) (get (:assignments r) 3)))))))

(deftest nmi-contingency-test
  (testing "identical, permuted, independent and trivial partitions"
    (let [a {:a 0 :b 0 :c 1 :d 1}
          b {:a 7 :b 7 :c 3 :d 3}
          x {:a 0 :b 1 :c 0 :d 1}]
      (is (close? 1.0 (comm/nmi a a)))
      (is (close? 1.0 (comm/nmi a b)))
      (is (close? 0.0 (comm/nmi a x)))
      (is (close? 0.0 (comm/nmi a {:a 0 :b 0 :c 0 :d 0})))
      (is (close? 1.0 (comm/nmi {:a 0 :b 0} {:a 5 :b 5}))))))

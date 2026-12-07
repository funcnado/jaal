(ns jaal.analytics-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.approximate :as approx]
            [jaal.centrality :as cent]
            [jaal.core :as jaal]
            [jaal.generator.classic :as classic]
            [jaal.health :as health]
            [jaal.property :as prop]))

(defn- close?
  ([a b] (close? a b 1e-5))
  ([a b eps] (< (abs (- (double a) (double b))) eps)))

;; =============================================================================
;; Centrality
;; =============================================================================

(deftest centrality-test
  (testing "degree centrality (undirected, directed modes, unnormalized, empty)"
    (let [s5   (classic/star 5)
          ddeg (cent/degree s5)
          dir  (jaal/from-edges :directed [[0 1] [0 2] [1 2]])]
      (is (= {} (cent/degree (jaal/undirected))))
      (is (= {0 0.0} (cent/degree (jaal/add-node (jaal/undirected) 0))))
      (is (close? 1.0 (get ddeg 0)))
      (is (close? 0.25 (get ddeg 1)))
      (is (= ddeg (cent/degree-total s5)))
      (is (close? 4.0 (get (cent/degree s5 {:normalized? false}) 0)))
      (is (close? 1.0 (get (cent/degree dir {:mode :out}) 0)))
      (is (close? 0.0 (get (cent/degree dir {:mode :in}) 0)))
      (is (close? 1.0 (get (cent/degree dir {:mode :in}) 2)))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #":mode"
                            (cent/degree s5 {:mode :bogus})))))

  (testing "closeness & harmonic centrality (connected & disconnected + WF correction)"
    (let [s5   (classic/star 5)
          disc (-> (jaal/from-edges :undirected [[0 1] [1 2]])
                   (jaal/add-node 3))]
      (is (close? 1.0 (get (cent/closeness s5) 0)))
      (is (close? (/ 4.0 7.0) (get (cent/closeness s5) 1)))
      (is (close? 1.0 (get (cent/harmonic s5) 0)))
      (is (close? (/ (+ 1.0 0.5 0.5 0.5) 4.0) (get (cent/harmonic s5) 1)))
      ;; Disconnected: default closeness = 0.0; :wf-improved? > 0.0; harmonic > 0.0
      (is (close? 0.0 (get (cent/closeness disc) 1)))
      (is (pos? (get (cent/closeness disc {:wf-improved? true}) 1)))
      (is (close? (/ 2.0 3.0) (get (cent/harmonic disc) 1)))
      (is (close? 0.0 (get (cent/harmonic disc) 3)))))

  (testing "betweenness & edge-betweenness"
    (let [s5  (classic/star 5)
          p4  (classic/path 4)
          bar (classic/barbell 3 0)]
      ;; Star center sits on all C(4,2) = 6 pairs
      (is (close? 6.0 (get (cent/betweenness s5) 0)))
      (is (close? 0.0 (get (cent/betweenness s5) 1)))
      (is (close? 1.0 (get (cent/betweenness s5 {:normalized? true}) 0)))
      ;; Path 0-1-2-3: nodes 1 and 2 sit on 2 pairs each
      (is (close? 2.0 (get (cent/betweenness p4) 1)))
      (is (close? 2.0 (get (cent/betweenness p4) 2)))
      ;; Barbell bridge (2, 3) carries all 3*3 = 9 cross-clique shortest paths!
      (let [eb (cent/edge-betweenness bar)]
        (is (close? 9.0 (get eb #{2 3})))
        (is (> (get eb #{2 3}) (get eb #{0 1}))))))

  (testing "PageRank, HITS, Eigenvector, Katz, and Alpha centrality"
    (let [s5  (classic/star 5)
          pr  (cent/pagerank s5)
          dag (jaal/from-edges :directed [[0 2] [0 3] [1 2] [1 3]])
          h   (cent/hits dag)
          ev  (cent/eigenvector s5)
          kz  (cent/katz s5)
          al  (cent/alpha s5 {:alpha 0.1 :exo {0 2.0 1 1.0 2 1.0 3 1.0 4 1.0}})]
      ;; PageRank sums to 1.0, even with dangling nodes
      (is (close? 1.0 (reduce + 0.0 (vals pr))))
      (is (> (get pr 0) (get pr 1)))
      (is (close? 1.0 (reduce + 0.0 (vals (cent/pagerank dag)))))
      ;; HITS on directed K_{2,2}: 0,1 are pure hubs; 2,3 are pure authorities
      (is (> (get-in h [:hubs 0]) (get-in h [:hubs 2])))
      (is (> (get-in h [:authorities 2]) (get-in h [:authorities 0])))
      ;; Eigenvector, Katz, Alpha rank star center highest
      (is (> (get ev 0) (get ev 1)))
      (is (> (get kz 0) (get kz 1)))
      (is (> (get al 0) (get al 1)))
      ;; Empty graph edge cases
      (is (= {} (cent/pagerank (jaal/undirected))))
      (is (= {:hubs {} :authorities {}} (cent/hits (jaal/directed))))
      (is (= {} (cent/eigenvector (jaal/undirected))))
      (is (= {} (cent/katz (jaal/undirected)))))))

;; =============================================================================
;; Health Metrics
;; =============================================================================

(deftest health-test
  (testing "eccentricity, diameter, radius"
    (let [p5   (classic/path 5)
          s5   (classic/star 5)
          k4   (classic/complete 4)
          disc (jaal/from-edges :undirected [[0 1] [2 3]])
          one  (jaal/add-node (jaal/undirected) :only)]
      (is (= 4 (health/eccentricity p5 0)))
      (is (= 2 (health/eccentricity p5 2)))
      (is (= 4 (health/diameter p5)))
      (is (= 2 (health/radius p5)))
      (is (= 2 (health/diameter s5)))
      (is (= 1 (health/radius s5)))
      (is (= 1 (health/diameter k4) (health/radius k4)))
      (is (= 0 (health/diameter one) (health/radius one)))
      (is (nil? (health/diameter disc)))
      (is (nil? (health/radius disc)))
      (is (nil? (health/diameter (jaal/undirected))))))

  (testing "assortativity, average-path-length, global & local efficiency"
    (let [s5   (classic/star 5)
          k4   (classic/complete 4)
          p3   (classic/path 3)
          ;; Assortative graph: K4 (deg 3) + disjoint edge (deg 1) => r = +1.0
          assg (jaal/add-edge k4 10 11 1)
          disc (jaal/from-edges :undirected [[0 1] [2 3]])]
      ;; Star is maximally disassortative (-1.0); K4 is regular (0.0); assg is +1.0
      (is (close? -1.0 (health/assortativity s5)))
      (is (close? 0.0 (health/assortativity k4)))
      (is (close? 1.0 (health/assortativity assg)))
      (is (close? 0.0 (health/assortativity (jaal/undirected))))
      ;; APL
      (is (close? 1.0 (health/average-path-length k4)))
      (is (close? (/ 4.0 3.0) (health/average-path-length p3)))
      (is (nil? (health/average-path-length disc)))
      ;; Efficiency
      (is (close? 0.5 (health/efficiency p3 0 2)))
      (is (close? 0.0 (health/efficiency p3 0 0)))
      (is (close? 0.0 (health/efficiency disc 0 2)))
      (is (close? 1.0 (health/global-efficiency k4)))
      (is (close? 1.0 (health/local-efficiency k4 0)))
      (is (close? 1.0 (health/average-local-efficiency k4)))
      (is (close? 0.0 (health/local-efficiency s5 0)))
      (is (close? (/ 1.0 3.0) (health/global-efficiency disc))))))

;; =============================================================================
;; Approximations
;; =============================================================================

(deftest approximate-test
  (testing "sampled metrics match exact when :samples == order, and respect :seed"
    (let [g (classic/barbell 4 2)]
      (is (= 5 (approx/diameter g {:sweeps 4 :seed 42})))
      (is (nil? (approx/diameter (jaal/from-edges :undirected [[0 1] [2 3]]))))
      (is (= (cent/betweenness g)
             (approx/betweenness g {:samples 10 :seed 1})))
      (is (close? (health/average-path-length g)
                  (approx/average-path-length g {:samples 10 :seed 1})))
      (is (close? (health/global-efficiency g)
                  (approx/global-efficiency g {:samples 10 :seed 1})))
      (let [c-ex (cent/closeness g)
            c-ap (approx/closeness g {:samples 10 :seed 1})
            h-ex (cent/harmonic g)
            h-ap (approx/harmonic g {:samples 10 :seed 1})]
        (doseq [u (jaal/nodes g)]
          (is (close? (get c-ex u) (get c-ap u)))
          (is (close? (get h-ex u) (get h-ap u)))))))

  (testing "transitivity, 2-approx vertex cover, greedy max-clique, tree-decomposition"
    (let [k4  (classic/complete 4)
          s5  (classic/star 5)
          pet (classic/petersen)]
      (is (close? 1.0 (approx/transitivity k4 {:samples 200 :seed 7})))
      (is (close? 0.0 (approx/transitivity s5 {:samples 200 :seed 7})))
      ;; Vertex cover on S5: OPT = 1 (center), 2-approx gives 2 (center + 1 leaf)
      (let [vc (approx/vertex-cover s5)]
        (is (= 2 (count vc)))
        (is (contains? vc 0)))
      (is (= 4 (count (approx/max-clique k4))))
      (is (= 2 (count (approx/max-clique pet))))
      (is (prop/valid-tree-decomposition? (approx/tree-decomposition pet) pet))
      (is (pos? (approx/treewidth-upper-bound pet)))
      ;; Undirected-only checks throw on directed
      (doseq [f [approx/transitivity approx/vertex-cover approx/max-clique]]
        (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                              #"undirected"
                              (f (jaal/directed))))))))

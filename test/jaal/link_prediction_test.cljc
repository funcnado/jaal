(ns jaal.link-prediction-test
  (:require [clojure.math :as math]
            [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.link-prediction :as lp]))

(defn- approx=
  ([a b] (approx= a b 1e-9))
  ([a b eps] (<= (abs (- (double a) (double b))) (double eps))))

(deftest exact-link-prediction-indices-test
  ;; Graph:
  ;;   a -- c -- b
  ;;   a -- d -- b
  ;;   c -- e (so deg(c) = 3, deg(d) = 2)
  ;;   a -- f (so deg(a) = 3, deg(b) = 2)
  ;;   solo (isolated, deg = 0)
  (let [g (-> (jaal/undirected)
              (jaal/add-node :solo)
              (jaal/add-edges [[:a :c] [:c :b]
                               [:a :d] [:d :b]
                               [:c :e] [:a :f]]))
        c (csr/from-graph g)]
    (doseq [gr [g c]]
      (testing (if (csr/csr? gr) "CSRGraph" "Graph")
        ;; N(a) = {c, d, f} (deg 3), N(b) = {c, d} (deg 2), common = {c, d} (2), union = {c, d, f} (3)
        (is (= 2 (lp/common-neighbors gr :a :b)))
        (is (approx= (/ 2.0 3.0) (lp/jaccard gr :a :b)))
        (is (approx= (+ (/ 1.0 (math/log 3.0)) (/ 1.0 (math/log 2.0)))
                     (lp/adamic-adar gr :a :b)))
        (is (approx= (+ (/ 1.0 3.0) (/ 1.0 2.0))
                     (lp/resource-allocation gr :a :b)))
        (is (= 6 (lp/preferential-attachment gr :a :b)))
        (is (approx= (/ 2.0 (math/sqrt 6.0)) (lp/salton gr :a :b)))
        (is (approx= (lp/salton gr :a :b) (lp/cosine gr :a :b)))
        (is (approx= (/ 4.0 5.0) (lp/sorensen gr :a :b)))
        (is (approx= (/ 2.0 2.0) (lp/hub-promoted gr :a :b)))
        (is (approx= (/ 2.0 3.0) (lp/hub-depressed gr :a :b)))
        (is (approx= (/ 2.0 6.0) (lp/leicht-holme-newman gr :a :b)))

        ;; Edge cases: same node, isolated node, missing node
        (is (= 1.0 (lp/jaccard gr :a :a)))
        (is (= 1.0 (lp/jaccard gr :solo :solo)))
        (is (= 0.0 (lp/jaccard gr :solo :a)))
        (is (= 0.0 (lp/jaccard gr :missing :a)))
        (is (= 0 (lp/common-neighbors gr :missing :a)))
        (is (= 0 (lp/preferential-attachment gr :solo :a)))
        (is (= 0.0 (lp/adamic-adar gr :solo :a)))
        (is (= 0.0 (lp/resource-allocation gr :solo :a)))
        (is (= 0.0 (lp/salton gr :solo :a)))
        (is (= 0.0 (lp/sorensen gr :solo :a)))
        (is (= 0.0 (lp/hub-promoted gr :solo :a)))
        (is (= 0.0 (lp/hub-depressed gr :solo :a)))
        (is (= 0.0 (lp/leicht-holme-newman gr :solo :a)))
        ;; deg(f) = 1: for (:a, :a), common neighbor :f has deg 1 -> skipped in Adamic-Adar, counted in RA
        (is (approx= (+ (/ 1.0 (math/log 3.0)) (/ 1.0 (math/log 2.0)))
                     (lp/adamic-adar gr :a :a)))
        (is (approx= (+ (/ 1.0 3.0) (/ 1.0 2.0) 1.0)
                     (lp/resource-allocation gr :a :a)))))))

(deftest directed-link-prediction-test
  ;; Directed: 0->2, 0->3, 1->2, 1->3, 2->0, 2->1, 3->0
  ;; Out-neighbors of 0 = {2, 3}, of 1 = {2, 3}; out-deg(2) = 2, out-deg(3) = 1
  (let [g (jaal/from-edges :directed [[0 2] [0 3] [1 2] [1 3] [2 0] [2 1] [3 0]])
        c (csr/from-graph g)]
    (doseq [gr [g c]]
      (is (= 2 (lp/common-neighbors gr 0 1)))
      (is (approx= 1.0 (lp/jaccard gr 0 1)))
      ;; out-deg(2)=2 qualifies for AA, out-deg(3)=1 skipped
      (is (approx= (/ 1.0 (math/log 2.0)) (lp/adamic-adar gr 0 1)))
      (is (approx= (+ 0.5 1.0) (lp/resource-allocation gr 0 1)))
      (is (= 4 (lp/preferential-attachment gr 0 1))))))

(deftest score-pairs-and-predict-links-test
  (let [g (jaal/from-edges :undirected [[:a :b] [:a :c] [:b :c] [:b :d] [:c :d] [:d :e]])
        c (csr/from-graph g)]
    (testing "score-pairs with keyword and custom fn"
      (let [ps [[:a :d] [:a :e] [:b :e]]]
        (is (= (lp/score-pairs g :common-neighbors ps)
               (lp/score-pairs c :common-neighbors ps)))
        (is (= [2 0 1] (mapv :score (lp/score-pairs c :common-neighbors ps))))
        (is (= [4 0 2] (mapv :score (lp/score-pairs c (fn [gr u v] (* 2 (lp/common-neighbors gr u v))) ps))))))

    (testing "predict-links ranking, :top-k, :min-score, and :two-hop candidates"
      (let [all-g  (lp/predict-links g {:metric :adamic-adar})
            all-c  (lp/predict-links c {:metric :adamic-adar})
            hop-g  (lp/predict-links g {:metric :adamic-adar :candidates :two-hop})
            hop-c  (lp/predict-links c {:metric :adamic-adar :candidates :two-hop})
            top2   (lp/predict-links c {:metric :common-neighbors :top-k 2})
            filt   (lp/predict-links c {:metric :common-neighbors :min-score 2})]
        ;; Highest predicted non-edge is (:a, :d) with 2 shared neighbors {:b, :c}
        (is (= #{:a :d} #{(:from (first all-g)) (:to (first all-g))}))
        (is (= #{:a :d} #{(:from (first all-c)) (:to (first all-c))}))
        (is (= (count all-g) (count all-c)))
        (is (= (set (map (fn [{:keys [from to]}] #{from to}) hop-g))
               (set (map (fn [{:keys [from to]}] #{from to}) hop-c))))
        (is (= 2 (count top2)))
        (is (= 1 (count filt)))
        (is (= 2 (:score (first filt))))))

    (testing "predict-links on directed CSR with :two-hop"
      (let [gd (jaal/from-edges :directed [[0 2] [1 2] [2 3]])
            cd (csr/from-graph gd {:bidirectional? false})
            r-g (lp/predict-links gd {:metric :common-neighbors :candidates :two-hop})
            r-c (lp/predict-links cd {:metric :common-neighbors :candidates :two-hop})]
        (is (= (set r-g) (set r-c)))
        (is (= #{{:from 0 :to 1 :score 1} {:from 1 :to 0 :score 1}} (set r-c)))))

    (testing "validation errors"
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (lp/score-pairs c :bogus [[:a :d]])))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (lp/predict-links c {:candidates :three-hop})))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                   (lp/predict-links c {:top-k -1}))))))

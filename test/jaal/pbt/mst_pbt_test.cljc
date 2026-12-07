(ns jaal.pbt.mst-pbt-test
  "Property-based tests for jaal.mst: Kruskal, Prim, Boruvka, Maximum Spanning
   Tree, Wilson's Uniform Spanning Tree, and Chu-Liu/Edmonds' Minimum Spanning
   Arborescence."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.mst :as mst]
            [jaal.pbt.generators :as g]
            [jaal.transform :as tx]
            [jaal.traversal :as t]))

(def ^:private gen-weighted-undirected
  (gen/let [n  (gen/choose 0 12)
            e  (gen/choose 0 25)
            gr (g/gen-graph-custom :undirected n e (gen/choose 1 20))]
    gr))

(def ^:private gen-weighted-directed-nonempty
  (gen/let [n  (gen/choose 1 8)
            e  (gen/choose 0 20)
            gr (g/gen-graph-custom :directed n e (gen/choose 1 20))]
    gr))

(defn- valid-spanning-forest?
  [orig edges]
  (let [n-nodes    (jaal/order orig)
        n-comps    (count (conn/connected-components orig))
        forest     (reduce (fn [acc {:keys [from to weight]}]
                             (jaal/add-edge acc from to weight))
                           (reduce jaal/add-node (jaal/undirected) (jaal/nodes orig))
                           edges)
        orig-comps (set (map set (conn/connected-components orig)))
        for-comps  (set (map set (conn/connected-components forest)))]
    (and (= (count edges) (- n-nodes n-comps))
         ;; Every selected edge exists in original with matching weight
         (every? (fn [{:keys [from to weight]}]
                   (and (not= from to)
                        (jaal/has-edge? orig from to)
                        (= weight (jaal/edge-data orig from to))))
                 edges)
         ;; Exact same connected components (and V - C edges => acyclic forest)
         (= orig-comps for-comps))))

(defspec kruskal-prim-boruvka-agree-and-form-valid-spanning-forest 100
  (prop/for-all [gr gen-weighted-undirected]
    (let [k (mst/kruskal gr)
          p (mst/prim gr)
          b (mst/boruvka gr)]
      (and (= (:total-weight k) (:total-weight p) (:total-weight b))
           (valid-spanning-forest? gr (:edges k))
           (valid-spanning-forest? gr (:edges p))
           (valid-spanning-forest? gr (:edges b))))))

(defspec max-spanning-tree-matches-negated-mst 100
  (prop/for-all [gr gen-weighted-undirected]
    (let [min-st  (mst/kruskal gr)
          max-st  (mst/maximum-spanning-tree gr)
          neg-mst (mst/kruskal (tx/map-edges gr -))]
      (and (valid-spanning-forest? gr (:edges max-st))
           (>= (:total-weight max-st) (:total-weight min-st))
           (= (:total-weight max-st) (- (:total-weight neg-mst)))))))

(defspec wilson-produces-valid-spanning-forest 100
  (prop/for-all [gr gen-weighted-undirected]
    (let [res (mst/uniform-spanning-tree gr)]
      (valid-spanning-forest? gr (:edges res)))))

(defspec edmonds-msa-sound-complete-and-no-worse-than-bfs-tree 100
  (prop/for-all [gr gen-weighted-directed-nonempty]
    (let [root      0
          reachable (= (count (t/bfs gr root)) (jaal/order gr))
          res       (mst/minimum-arborescence gr root)]
      (if-not reachable
        (nil? res)
        (let [edges (:edges res)
              arb   (reduce (fn [acc {:keys [from to weight]}]
                              (jaal/add-edge acc from to weight))
                            (reduce jaal/add-node (jaal/directed) (jaal/nodes gr))
                            edges)
              ;; Compare against a BFS spanning tree's weight as an upper bound
              bfs-w (t/fold-walk gr root 0
                                 (fn [acc u {:keys [parent depth]}]
                                   [:continue (if (pos? depth)
                                                (+ acc (jaal/edge-data gr parent u))
                                                acc)]))]
          (and (some? res)
               (= (dec (jaal/order gr)) (count edges))
               ;; Every edge exists in original graph
               (every? (fn [{:keys [from to weight]}]
                         (and (jaal/has-edge? gr from to)
                              (= weight (jaal/edge-data gr from to))))
                       edges)
               ;; Root has in-degree 0, all other nodes have in-degree 1
               (= 0 (jaal/in-degree arb root))
               (every? #(= 1 (jaal/in-degree arb %))
                       (remove #(= % root) (jaal/nodes gr)))
               ;; All nodes reachable from root in arborescence
               (= (jaal/order gr) (count (t/bfs arb root)))
               ;; MSA total weight <= BFS tree total weight
               (<= (:total-weight res) bfs-w)))))))

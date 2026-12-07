(ns jaal.pbt.community-pbt-test
  "Property-based tests for jaal.community: partition normalization, Leiden
   connectedness theorem, modularity bounds, NMI symmetry/invariance, triangle &
   clustering invariants, CPM triangle coverage, and local seed containment."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop-check]
               :cljs [clojure.test.check.properties :as prop-check :include-macros true])
            [jaal.community :as comm]
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]
            [jaal.property :as prop]
            [jaal.transform :as tx]))

(defn- valid-normalized-partition?
  [g {:keys [assignments communities num-communities]}]
  (let [nodes (set (jaal/nodes g))]
    (and (= nodes (set (keys assignments)))
         (= num-communities (count communities))
         (= (set (range num-communities)) (set (keys communities)))
         (= nodes (reduce into #{} (vals communities)))
         (= (count nodes) (reduce + 0 (map count (vals communities))))
         (every? (fn [[u cid]] (contains? (get communities cid) u)) assignments))))

(def ^:private gen-small-loopless-undirected
  (gen/let [n   (gen/choose 0 9)
            e   (gen/choose 0 20)
            raw (g/gen-graph-custom :undirected n e (gen/return 1))]
    (tx/remove-self-loops raw)))

(defspec all-partition-detectors-produce-valid-normalized-partitions 40
  (prop-check/for-all [gr   gen-small-loopless-undirected
                       seed (gen/choose 1 10000)]
    (let [results [(comm/label-propagation gr {:seed seed})
                   (comm/louvain gr {:seed seed})
                   (comm/leiden gr {:seed seed})
                   (comm/walktrap gr {:walk-length 3})
                   (comm/infomap gr {:seed seed :max-iterations 30})
                   (comm/girvan-newman gr)
                   (comm/fluid-communities gr {:k 2 :seed seed})]]
      (every? (fn [res]
                (let [q (comm/modularity gr res)]
                  (and (valid-normalized-partition? gr res)
                       (>= q -0.500001)
                       (<= q 1.000001))))
              results))))

(defspec leiden-guarantees-every-community-is-internally-connected 80
  (prop-check/for-all [gr   (gen/let [n   (gen/choose 1 12)
                                      e   (gen/choose 0 28)
                                      raw (g/gen-graph-custom :undirected n e (gen/choose 1 5))]
                              (tx/remove-self-loops raw))
                       seed (gen/choose 1 10000)]
    (let [res (comm/leiden gr {:seed seed})]
      (and (valid-normalized-partition? gr res)
           ;; Leiden's defining guarantee: every detected community induces a connected subgraph!
           (every? (fn [c-nodes]
                     (prop/connected? (tx/subgraph gr c-nodes)))
                   (vals (:communities res)))))))

(defspec louvain-and-leiden-modularity-never-worse-than-trivial-partitions 60
  (prop-check/for-all [gr   gen-small-loopless-undirected
                       seed (gen/choose 1 10000)]
    (let [nodes (jaal/nodes gr)
          q-one (comm/modularity gr (zipmap nodes (repeat 0)))
          q-sng (comm/modularity gr (zipmap nodes (range)))
          q-lv  (comm/modularity gr (comm/louvain gr {:seed seed}))
          q-ld  (comm/modularity gr (comm/leiden gr {:seed seed}))]
      (and (>= q-lv (- (max q-one q-sng) 1e-5))
           (>= q-ld (- (max q-one q-sng) 1e-5))))))

(defspec nmi-symmetry-identity-bounds-and-label-invariance 80
  (prop-check/for-all [n  (gen/choose 1 12)
                       a1 (gen/vector (gen/choose 0 4) 12)
                       a2 (gen/vector (gen/choose 0 4) 12)]
    (let [nodes (range n)
          p1    (zipmap nodes a1)
          p2    (zipmap nodes a2)
          p1'   (zipmap nodes (map #(+ 100 (* % 7)) a1))
          v12   (comm/nmi p1 p2)
          v21   (comm/nmi p2 p1)]
      (and (< (abs (- 1.0 (comm/nmi p1 p1))) 1e-9)
           (< (abs (- 1.0 (comm/nmi p1 p1'))) 1e-9)
           (< (abs (- v12 v21)) 1e-9)
           (>= v12 -1e-9)
           (<= v12 1.000001)))))

(defspec triangles-clustering-and-transitivity-invariants 80
  (prop-check/for-all [gr gen-small-loopless-undirected]
    (let [tpn  (comm/triangles-per-node gr)
          tot  (comm/count-triangles gr)
          tr   (comm/transitivity gr)
          acc  (comm/average-clustering-coefficient gr)
          dens (comm/density gr)]
      (and (= (* 3 tot) (reduce + 0 (vals tpn)))
           (>= tr 0.0) (<= tr 1.000001)
           (>= acc 0.0) (<= acc 1.000001)
           (>= dens 0.0) (<= dens 1.000001)))))

(defspec cpm-k3-members-all-belong-to-triangles-and-local-contains-seeds 60
  (prop-check/for-all [gr gen-small-loopless-undirected]
    (let [tpn   (comm/triangles-per-node gr)
          ov    (comm/clique-percolation gr {:k 3})
          nodes (vec (jaal/nodes gr))
          loc   (if (seq nodes) (comm/local-community gr [(first nodes)]) #{})]
      (and (every? (fn [u] (pos? (get tpn u 0))) (keys (:memberships ov)))
           (if (seq nodes)
             (and (contains? loc (first nodes))
                  (every? #(jaal/has-node? gr %) loc))
             (empty? loc))))))

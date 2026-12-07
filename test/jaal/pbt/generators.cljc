(ns jaal.pbt.generators
  "Reusable test.check generators for property-based testing of Jaal graphs
   and algorithms, mirroring Yog's qcheck_generators."
  (:require #?(:clj  [clojure.test.check.generators :as gen]
               :cljs [clojure.test.check.generators :as gen :include-macros true])
            [jaal.core :as jaal]))

(def gen-graph-type
  "Generates `:directed` or `:undirected`."
  (gen/elements [:directed :undirected]))

(defn gen-edge-triple
  "Generates `[src dst weight]` with `src` and `dst` in `[0, num-nodes)`."
  ([num-nodes]
   (gen-edge-triple num-nodes (gen/choose 1 100)))
  ([num-nodes weight-gen]
   (if (zero? num-nodes)
     (gen/return [0 0 1])
     (gen/tuple (gen/choose 0 (dec num-nodes))
                (gen/choose 0 (dec num-nodes))
                weight-gen))))

(defn- build-nodes
  [kind num-nodes]
  (reduce (fn [g i] (jaal/add-node g i i))
          (jaal/new-graph kind)
          (range num-nodes)))

(defn gen-graph-custom
  "Generates a graph of `kind` with `num-nodes` nodes (`0..n-1`) and up to
   `num-edges` random edges."
  ([kind num-nodes num-edges]
   (gen-graph-custom kind num-nodes num-edges (gen/choose 1 100)))
  ([kind num-nodes num-edges weight-gen]
   (if (zero? num-nodes)
     (gen/return (jaal/new-graph kind))
     (gen/fmap (fn [edges]
                 (jaal/add-edges (build-nodes kind num-nodes) edges))
               (gen/vector (gen-edge-triple num-nodes weight-gen) num-edges)))))

(def gen-graph
  "Generates a random directed or undirected graph (0-15 nodes, 0-30 edges)."
  (gen/let [kind      gen-graph-type
            num-nodes (gen/choose 0 15)
            num-edges (gen/choose 0 30)
            graph     (gen-graph-custom kind num-nodes num-edges)]
    graph))

(def gen-directed-graph
  "Generates a random directed graph (0-15 nodes, 0-30 edges)."
  (gen/let [num-nodes (gen/choose 0 15)
            num-edges (gen/choose 0 30)
            graph     (gen-graph-custom :directed num-nodes num-edges)]
    graph))

(def gen-undirected-graph
  "Generates a random undirected graph (0-15 nodes, 0-30 edges)."
  (gen/let [num-nodes (gen/choose 0 15)
            num-edges (gen/choose 0 30)
            graph     (gen-graph-custom :undirected num-nodes num-edges)]
    graph))

(defn gen-graph-and-edge
  "Generates `[graph [src dst weight]]` where `src` and `dst` are valid nodes
   in `graph` (1-15 nodes)."
  [kind]
  (gen/let [num-nodes (gen/choose 1 15)
            num-edges (gen/choose 0 30)
            graph     (gen-graph-custom kind num-nodes num-edges)
            edge      (gen-edge-triple num-nodes)]
    [graph edge]))

(def gen-star-graph
  "Generates `[graph center leaves]` where center is `0` and leaves are `1..n-1`."
  (gen/let [num-nodes (gen/choose 3 10)]
    (let [leaves (vec (range 1 num-nodes))
          g      (reduce (fn [acc leaf] (jaal/add-edge acc 0 leaf 1))
                         (build-nodes :undirected num-nodes)
                         leaves)]
      [g 0 leaves])))

(defn gen-unweighted-graph
  "Generates a graph of `kind` where all edge weights are `1`."
  [kind]
  (gen/let [num-nodes (gen/choose 1 15)
            num-edges (gen/choose 0 30)
            graph     (gen-graph-custom kind num-nodes num-edges (gen/return 1))]
    graph))

(defn gen-negative-weight-graph
  "Generates a graph of `kind` with edge weights in `[-20, 50]`."
  [kind]
  (gen/let [num-nodes (gen/choose 3 10)
            num-edges (gen/choose 0 20)
            graph     (gen-graph-custom kind num-nodes num-edges (gen/choose -20 50))]
    graph))

(def gen-tree
  "Generates a random connected acyclic undirected tree (2-15 nodes)."
  (gen/let [num-nodes (gen/choose 2 15)
            parents   (apply gen/tuple (for [i (range 1 num-nodes)]
                                         (gen/choose 0 (dec i))))]
    (reduce (fn [g [i parent]] (jaal/add-edge g parent i 1))
            (build-nodes :undirected num-nodes)
            (map vector (range 1 num-nodes) parents))))

(def gen-dag
  "Generates a random Directed Acyclic Graph where every edge satisfies `u < v`."
  (gen/bind
   (gen/choose 1 15)
   (fn [num-nodes]
     (if (< num-nodes 2)
       (gen/return (build-nodes :directed num-nodes))
       (let [max-edges (min 30 (quot (* num-nodes (dec num-nodes)) 2))
             dag-edge  (gen/let [u (gen/choose 0 (- num-nodes 2))
                                 v (gen/choose (inc u) (dec num-nodes))
                                 w (gen/choose 1 100)]
                         [u v w])]
         (gen/let [num-edges (gen/choose 0 max-edges)
                   edges     (gen/vector dag-edge num-edges)]
           (jaal/add-edges (build-nodes :directed num-nodes) edges)))))))

(ns jaal.io-render-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.dag :as dag]
            [jaal.generator.maze :as maze]
            [jaal.grid :as grid]
            [jaal.io.edn :as io-edn]
            [jaal.io.graphml :as graphml]
            [jaal.io.json :as io-json]
            [jaal.io.list :as io-list]
            [jaal.io.matrix :as io-matrix]
            [jaal.io.tgf :as tgf]
            [jaal.multi :as multi]
            [jaal.render.ascii :as ascii]
            [jaal.render.dot :as dot]
            [jaal.render.mermaid :as mermaid]))

;; =============================================================================
;; Renderers: DOT, Mermaid, ASCII/Unicode
;; =============================================================================

(deftest dot-renderer-test
  (testing "directed, undirected, DAG, MultiGraph, highlights & clusters"
    (let [dg  (-> (jaal/directed)
                  (jaal/add-node :a "Start \"A\"")
                  (jaal/add-node :b "End")
                  (jaal/add-edge :a :b 5))
          ug  (jaal/from-edges :undirected [[1 2 3] [2 3 4]])
          d   (dag/from-edges! [[:x :y 1]])
          mg  (multi/from-edges :directed [[:a :b "r1"] [:a :b "r2"]])
          s1  (dot/to-dot dg {:graph-name "Flow" :rankdir "LR"
                              :graph-attrs {:bgcolor "transparent"}
                              :highlight-nodes #{:a}
                              :highlight-edges #{[:a :b]}
                              :subgraphs [{:id "cluster_1" :label "Group 1" :nodes [:a :b]}]})
          s2  (dot/to-dot ug)
          s3  (dot/to-dot d)
          s4  (dot/to-dot mg)]
      (is (str/starts-with? s1 "digraph Flow {"))
      (is (str/includes? s1 "rankdir=\"LR\""))
      (is (str/includes? s1 "Start \\\"A\\\""))
      (is (str/includes? s1 "subgraph cluster_1"))
      (is (str/includes? s1 "a -> b"))
      (is (str/starts-with? s2 "graph G {"))
      (is (str/includes? s2 " -- "))
      (is (str/includes? s3 "x -> y"))
      (is (and (str/includes? s4 "r1") (str/includes? s4 "r2"))))))

(deftest mermaid-renderer-test
  (testing "directed, undirected, DAG, MultiGraph, shapes, highlights, reserved 'end'"
    (let [dg (jaal/from-edges :directed [[:start :end 2] [:end :done 3]])
          ug (jaal/from-edges :undirected [[1 2 1]])
          d  (dag/from-edges! [[:a :b 1]])
          mg (multi/from-edges :directed [[:a :b "e1"] [:a :b "e2"]])
          m1 (mermaid/to-mermaid dg {:direction :LR :node-shape :stadium
                                     :highlight-nodes #{:start}
                                     :highlight-edges #{[:start :end]}
                                     :subgraphs [{:id "s1" :label "Phase 1" :nodes [:start :end]}]})
          m2 (mermaid/to-mermaid ug {:node-shape :circle})
          m3 (mermaid/to-mermaid d {:node-shape :diamond})
          m4 (mermaid/to-mermaid mg {:node-shape :hexagon})]
      (is (str/starts-with? m1 "graph LR"))
      (is (str/includes? m1 "==>|\"2\"|"))
      (is (str/includes? m1 "style start "))
      (is (str/includes? m1 "subgraph s1"))
      (is (str/includes? m2 "---"))
      (is (str/includes? m3 "-->"))
      (is (and (str/includes? m4 "e1") (str/includes? m4 "e2"))))))

(deftest ascii-renderer-test
  (testing "ASCII & Unicode maze rendering with path/start/goal, grid & graph summary"
    (let [mz    (maze/recursive-backtracker 3 4 {:seed 42})
          a-str (ascii/maze->ascii mz {:style :ascii :start 0 :goal 11 :path [0 1 5]})
          u-str (ascii/maze->ascii mz {:style :unicode :start 0 :goal 11 :path [0 1]})
          gm    (grid/from-2d [[\. \#] [\. \.]])
          g     (jaal/from-edges :directed [[:a :b 3]])
          d     (dag/from-edges! [[:a :b 1]])
          mg    (multi/from-edges :undirected [[:a :b "x"] [:a :b "y"]])]
      (is (= 7 (count (str/split-lines a-str))))
      (is (str/includes? a-str " S "))
      (is (str/includes? a-str " E "))
      (is (str/includes? u-str "┌"))
      (is (str/includes? u-str "┘"))
      (is (= "" (ascii/maze->ascii {:graph (jaal/undirected) :rows 0 :cols 0})))
      (is (= ". #\n. ." (ascii/grid->ascii gm)))
      (is (str/includes? (ascii/graph->ascii g) "Directed Graph"))
      (is (str/includes? (ascii/graph->ascii d) "DAG"))
      (is (str/includes? (ascii/graph->ascii mg) "MultiGraph")))))

;; =============================================================================
;; I/O: EDN, List, Matrix, JSON Adapters, TGF, GraphML
;; =============================================================================

(deftest edn-io-test
  (testing "lossless roundtrip for Graph, DAG, and MultiGraph"
    (let [g  (-> (jaal/directed)
                 (jaal/add-node :a {:role :root})
                 (jaal/add-node :b [1 2 3])
                 (jaal/add-edge :a :b {:cost 4 :cap 10}))
          d  (dag/from-edges! [[:x :y 2] [:y :z 3]])
          mg (multi/from-edges :undirected [[:a :b "fast"] [:a :b "slow"]])]
      (is (= g (io-edn/parse (io-edn/serialize g))))
      (is (= d (io-edn/parse (io-edn/serialize d))))
      (is (= mg (io-edn/parse (io-edn/serialize mg))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"Unknown EDN"
                            (io-edn/from-data {:type :unknown}))))))

(deftest list-and-matrix-io-test
  (testing "edge list and adjacency list data & text roundtrips"
    (let [g   (-> (jaal/from-edges :directed [[1 2 5] [2 3 2.5]])
                  (jaal/add-node 4))
          el  (io-list/serialize-edge-list g)
          g1  (io-list/parse-edge-list :directed (str "# comment\n\n" el "\n"))
          al  (io-list/serialize-adjacency-list g {:weighted? true})
          g2  (io-list/parse-adjacency-list :directed al)]
      (is (= 5 (jaal/edge-data g1 1 2)))
      (is (= 2.5 (jaal/edge-data g1 2 3)))
      (is (= g g2))
      (is (= g (io-list/from-adjacency-list :directed (io-list/to-adjacency-list g))))))

  (testing "adjacency matrix data & CSV roundtrip"
    (let [g   (jaal/from-edges :undirected [[0 1 4] [1 2 7]])
          mat (io-matrix/to-matrix g {:nodes [0 1 2]})
          csv (io-matrix/serialize g {:nodes [0 1 2]})
          g1  (io-matrix/from-matrix :undirected (:matrix mat) {:nodes (:nodes mat)})
          g2  (io-matrix/parse :undirected csv {:nodes [0 1 2]})]
      (is (= [[0 4 0] [4 0 7] [0 7 0]] (:matrix mat)))
      (is (= g g1 g2)))))

(deftest json-adapters-test
  (testing "D3, Cytoscape, Vis.js, and NetworkX roundtrips"
    (let [g (-> (jaal/directed)
                (jaal/add-node :a "Alice")
                (jaal/add-node :b "Bob")
                (jaal/add-edge :a :b 9))]
      (is (= g (io-json/from-d3 :directed (io-json/to-d3 g))))
      (is (= g (io-json/from-cytoscape :directed (io-json/to-cytoscape g))))
      (is (= g (io-json/from-vis :directed (io-json/to-vis g))))
      (is (= g (io-json/from-networkx (io-json/to-networkx g)))))))

(deftest tgf-and-graphml-io-test
  (testing "TGF serialize and parse roundtrip"
    (let [g (-> (jaal/undirected)
                (jaal/add-node 1 "Alpha")
                (jaal/add-node 2 "Beta")
                (jaal/add-node 3 "Isolated")
                (jaal/add-edge 1 2 7))
          s (tgf/serialize g)
          g' (tgf/parse :undirected s)]
      (is (= g g'))))

  (testing "GraphML serialize and parse roundtrip with XML entity escaping"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A & B <1>")
                (jaal/add-node 2 "C \"quoted\"")
                (jaal/add-node 3 nil)
                (jaal/add-edge 1 2 3.5))
          xml (graphml/serialize g {:graph-id "Net"})
          g'  (graphml/parse xml)]
      (is (str/includes? xml "A &amp; B &lt;1&gt;"))
      (is (str/includes? xml "edgedefault=\"directed\""))
      (is (= g g'))
      ;; Undirected GraphML roundtrip
      (let [ug (jaal/from-edges :undirected [[1 2 4] [2 3 5]])]
        (is (= ug (graphml/parse (graphml/serialize ug))))))))

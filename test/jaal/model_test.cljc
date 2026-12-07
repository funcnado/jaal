(ns jaal.model-test
  (:require [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]))

;; =============================================================================
;; Graph Creation & Nodes
;; =============================================================================

(deftest graph-creation-test
  (testing "new directed graph"
    (let [g (jaal/directed)]
      (is (= :directed (:kind g)))
      (is (jaal/directed? g))
      (is (not (jaal/undirected? g)))
      (is (= 0 (jaal/order g)))
      (is (= 0 (jaal/edge-count g)))
      (is (empty? (:out-edges g)))
      (is (empty? (:in-edges g)))))

  (testing "new undirected graph"
    (let [g (jaal/undirected)]
      (is (= :undirected (:kind g)))
      (is (jaal/undirected? g))
      (is (not (jaal/directed? g))))))

(deftest add-and-update-nodes-test
  (testing "single node"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "Node A"))]
      (is (= 1 (jaal/node-count g)))
      (is (= "Node A" (jaal/node-data g 1)))))

  (testing "multiple nodes"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "Node A")
                (jaal/add-node 2 "Node B")
                (jaal/add-node 3 "Node C"))]
      (is (= 3 (jaal/node-count g)))
      (is (= "Node B" (jaal/node-data g 2)))))

  (testing "updating existing node replaces data"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "Original")
                (jaal/add-node 1 "Updated"))]
      (is (= 1 (jaal/node-count g)))
      (is (= "Updated" (jaal/node-data g 1))))))

;; =============================================================================
;; Adding Edges
;; =============================================================================

(deftest add-directed-edge-test
  (let [g (-> (jaal/directed)
              (jaal/add-node 1 "Node A")
              (jaal/add-node 2 "Node B")
              (jaal/add-edge 1 2 10))]
    (is (= {2 10} (jaal/out-edges g 1)))
    (is (= {1 10} (jaal/in-edges g 2)))
    (is (= {} (jaal/out-edges g 2)))
    (is (= {} (jaal/in-edges g 1)))
    (is (jaal/has-edge? g 1 2))
    (is (not (jaal/has-edge? g 2 1)))))

(deftest add-multiple-edges-test
  (testing "multiple outgoing edges"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-node 2 "B")
                (jaal/add-node 3 "C")
                (jaal/add-edges [[1 2 10] [1 3 20]]))]
      (is (= {2 10, 3 20} (jaal/out-edges g 1)))
      (is (= 2 (jaal/out-degree g 1)))))

  (testing "multiple incoming edges"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-node 2 "B")
                (jaal/add-node 3 "C")
                (jaal/add-edges [[1 3 10] [2 3 20]]))]
      (is (= {1 10, 2 20} (jaal/in-edges g 3)))
      (is (= 2 (jaal/in-degree g 3))))))

(deftest add-undirected-edge-test
  (let [g (-> (jaal/undirected)
              (jaal/add-node 1 "A")
              (jaal/add-node 2 "B")
              (jaal/add-edge 1 2 15))]
    (is (= {2 15} (jaal/out-edges g 1)))
    (is (= {1 15} (jaal/out-edges g 2)))
    (is (= {2 15} (jaal/in-edges g 1)))
    (is (= {1 15} (jaal/in-edges g 2)))))

(deftest update-edge-and-custom-data-test
  (testing "adding same edge replaces weight"
    (let [g (-> (jaal/directed)
                (jaal/add-edges [[1 2 10] [1 2 25]]))]
      (is (= {2 25} (jaal/out-edges g 1)))
      (is (= 1 (jaal/edge-count g)))))

  (testing "arbitrary node and edge data types"
    (let [g (-> (jaal/directed)
                (jaal/add-node :a 100)
                (jaal/add-node :b 200)
                (jaal/add-edge :a :b "labeled_edge"))]
      (is (= 100 (jaal/node-data g :a)))
      (is (= "labeled_edge" (jaal/edge-data g :a :b)))))

  (testing "complex directed graph"
    (let [g (-> (jaal/directed)
                (jaal/add-edges [[1 2 1.0]
                                 [1 3 2.0]
                                 [2 3 1.5]
                                 [3 4 3.0]
                                 [2 4 2.5]]))]
      (is (= 4 (jaal/node-count g)))
      (is (= 2 (jaal/out-degree g 1)))
      (is (= 2 (jaal/in-degree g 4)))
      (is (= 1 (jaal/out-degree g 3)))
      (is (= 2 (jaal/in-degree g 3)))))

  (testing "self-loop"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-edge 1 1 5))]
      (is (= {1 5} (jaal/out-edges g 1)))
      (is (= {1 5} (jaal/in-edges g 1))))))

;; =============================================================================
;; Successors, Predecessors, Neighbors, All Nodes
;; =============================================================================

(deftest successors-and-predecessors-test
  (testing "empty and nonexistent nodes"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-node 2 "B"))]
      (is (= {} (jaal/successors g 1)))
      (is (= {} (jaal/successors g 99)))
      (is (= {} (jaal/predecessors g 1)))
      (is (= {} (jaal/predecessors g 99)))))

  (testing "multiple successors and predecessors"
    (let [g (jaal/from-edges :directed [[1 2 10] [1 3 20] [1 4 30]
                                        [2 4 40] [3 4 50]])]
      (is (= {2 10, 3 20, 4 30} (jaal/successors g 1)))
      (is (= {1 30, 2 40, 3 50} (jaal/predecessors g 4)))
      (is (= #{2 3 4} (set (jaal/successor-ids g 1))))
      (is (= #{1 2 3} (set (jaal/predecessor-ids g 4)))))))

(deftest neighbors-test
  (testing "undirected neighbors equal successors"
    (let [g (jaal/from-edges :undirected [[1 2 10] [1 3 20]])]
      (is (= (jaal/successors g 1) (jaal/neighbors g 1)))
      (is (= {2 10, 3 20} (jaal/neighbors g 1)))))

  (testing "directed outgoing only"
    (let [g (jaal/from-edges :directed [[1 2 10] [1 3 20]])]
      (is (= {2 10, 3 20} (jaal/neighbors g 1)))))

  (testing "directed incoming only"
    (let [g (jaal/from-edges :directed [[2 1 10] [3 1 20]])]
      (is (= {2 10, 3 20} (jaal/neighbors g 1)))))

  (testing "directed both incoming and outgoing"
    (let [g (jaal/from-edges :directed [[1 2 10] [1 3 20] [4 1 30]])]
      (is (= {2 10, 3 20, 4 30} (jaal/neighbors g 1)))))

  (testing "directed bidirectional deduplicates preferring outgoing weight"
    (let [g (jaal/from-edges :directed [[1 2 10] [2 1 20]])]
      (is (= {2 10} (jaal/neighbors g 1)))
      (is (= {1 20} (jaal/neighbors g 2)))))

  (testing "isolated node has no neighbors"
    (let [g (-> (jaal/directed) (jaal/add-node 1 "A"))]
      (is (= {} (jaal/neighbors g 1)))
      (is (empty? (jaal/neighbor-ids g 1))))))

(deftest nodes-and-successor-ids-test
  (testing "empty graph"
    (is (empty? (jaal/nodes (jaal/directed)))))

  (testing "includes isolated nodes and deduplicates"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-node 2 "B")
                (jaal/add-node 3 "C")
                (jaal/add-node 4 "D")
                (jaal/add-edges [[1 2 10] [2 1 20] [2 3 30]]))]
      (is (= #{1 2 3 4} (set (jaal/nodes g))))))

  (testing "successor-ids consistency and self-loop"
    (let [g (jaal/from-edges :directed [[1 1 5] [1 2 10] [1 3 20]])]
      (is (= #{1 2 3} (set (jaal/successor-ids g 1))))
      (is (= (set (keys (jaal/successors g 1)))
             (set (jaal/successor-ids g 1))))
      (is (empty? (jaal/successor-ids g 99))))))

;; =============================================================================
;; Remove Node & Remove Edge
;; =============================================================================

(deftest remove-node-test
  (testing "directed node with incoming and outgoing edges"
    (let [g (-> (jaal/from-edges :directed [[1 2 10] [2 3 20] [3 2 30]])
                (jaal/remove-node 2))]
      (is (= 2 (jaal/node-count g)))
      (is (not (jaal/has-node? g 2)))
      (is (= {} (jaal/successors g 1)))
      (is (= {} (jaal/predecessors g 3)))
      (is (= {} (jaal/successors g 3)))))

  (testing "undirected node removal cleans both sides"
    (let [g (-> (jaal/from-edges :undirected [[1 2 10] [2 3 20]])
                (jaal/remove-node 2))]
      (is (= {} (jaal/neighbors g 1)))
      (is (= {} (jaal/neighbors g 3)))
      (is (= 0 (jaal/edge-count g)))))

  (testing "removing isolated node keeps other edges"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-node 2 "B")
                (jaal/add-node 3 "C")
                (jaal/add-edge 1 3 10)
                (jaal/remove-node 2))]
      (is (= 2 (jaal/node-count g)))
      (is (= {3 10} (jaal/successors g 1)))))

  (testing "removing node with self-loop"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-edge 2 2 10)
                (jaal/remove-node 2))]
      (is (= 1 (jaal/node-count g)))
      (is (not (jaal/has-node? g 2)))
      (is (= 0 (jaal/edge-count g))))))

(deftest remove-edge-test
  (testing "basic directed removal preserves nodes and other edges"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "A")
                (jaal/add-node 2 "B")
                (jaal/add-node 3 "C")
                (jaal/add-edges [[1 2 10] [1 3 20] [3 2 30]])
                (jaal/remove-edge 1 2))]
      (is (= 3 (jaal/node-count g)))
      (is (= "A" (jaal/node-data g 1)))
      (is (= {3 20} (jaal/successors g 1)))
      (is (= {3 30} (jaal/predecessors g 2)))))

  (testing "removing nonexistent edge is a no-op"
    (let [g  (jaal/from-edges :directed [[1 2 10]])
          g' (jaal/remove-edge g 1 99)]
      (is (= g g'))))

  (testing "undirected removal removes both directions and is idempotent"
    (let [g  (jaal/from-edges :undirected [[1 2 10]])
          g1 (jaal/remove-edge g 1 2)
          g2 (jaal/remove-edge g1 2 1)]
      (is (= {} (jaal/successors g1 1)))
      (is (= {} (jaal/successors g1 2)))
      (is (= g1 g2))))

  (testing "self-loop removal"
    (let [g (-> (jaal/from-edges :directed [[1 1 5]])
                (jaal/remove-edge 1 1))]
      (is (= {} (jaal/successors g 1)))
      (is (= {} (jaal/predecessors g 1)))
      (is (= 0 (jaal/edge-count g))))))

;; =============================================================================
;; add-edge-with-combine, add-edge-ensure, add-edge-with
;; =============================================================================

(deftest add-edge-with-combine-test
  (testing "new edge and repeated combines"
    (let [g (-> (jaal/directed)
                (jaal/add-edge-with-combine 1 2 10 +)
                (jaal/add-edge-with-combine 1 2 5 +)
                (jaal/add-edge-with-combine 1 2 3 +)
                (jaal/add-edge-with-combine 1 3 20 +))]
      (is (= {2 18, 3 20} (jaal/successors g 1)))))

  (testing "combine with max"
    (let [g (-> (jaal/directed)
                (jaal/add-edge 1 2 10)
                (jaal/add-edge-with-combine 1 2 15 max)
                (jaal/add-edge-with-combine 1 2 7 max))]
      (is (= {2 15} (jaal/successors g 1)))))

  (testing "undirected combine updates both directions"
    (let [g (-> (jaal/undirected)
                (jaal/add-edge 1 2 10)
                (jaal/add-edge-with-combine 1 2 5 +))]
      (is (= {2 15} (jaal/successors g 1)))
      (is (= {1 15} (jaal/successors g 2))))))

(deftest add-edge-ensure-test
  (testing "creates missing nodes with default data and preserves existing"
    (let [g (-> (jaal/directed)
                (jaal/add-node 1 "Alice")
                (jaal/add-edge-ensure 1 2 5 "anon")
                (jaal/add-edge-ensure 3 4 10 "anon"))]
      (is (= "Alice" (jaal/node-data g 1)))
      (is (= "anon" (jaal/node-data g 2)))
      (is (= "anon" (jaal/node-data g 3)))
      (is (= "anon" (jaal/node-data g 4)))
      (is (= {2 5} (jaal/successors g 1)))))

  (testing "undirected and self-loop"
    (let [g (-> (jaal/undirected)
                (jaal/add-edge-ensure 1 2 10 :x)
                (jaal/add-edge-ensure 3 3 5 :self))]
      (is (= {2 10} (jaal/successors g 1)))
      (is (= {1 10} (jaal/successors g 2)))
      (is (= :x (jaal/node-data g 1)))
      (is (= :self (jaal/node-data g 3))))))

(deftest add-edge-with-test
  (testing "derives missing node data from function while preserving existing"
    (let [db {2 "User:Bob"}
          lookup #(get db % (str "Unknown:" %))
          g (-> (jaal/directed)
                (jaal/add-node 1 "Custom:Alice")
                (jaal/add-edge-with 1 2 10 lookup)
                (jaal/add-edge-with 2 3 20 lookup))]
      (is (= "Custom:Alice" (jaal/node-data g 1)))
      (is (= "User:Bob" (jaal/node-data g 2)))
      (is (= "Unknown:3" (jaal/node-data g 3)))))

  (testing "undirected, identity, and self-loop"
    (let [g (-> (jaal/undirected)
                (jaal/add-edge-with 1 2 10 #(* 10 %))
                (jaal/add-edge-with 42 42 5 identity))]
      (is (= 10 (jaal/node-data g 1)))
      (is (= 20 (jaal/node-data g 2)))
      (is (= 42 (jaal/node-data g 42)))
      (is (= {2 10} (jaal/successors g 1)))
      (is (= {1 10} (jaal/successors g 2))))))

;; =============================================================================
;; Order, Edge Count, Transpose
;; =============================================================================

(deftest order-edge-count-and-transpose-test
  (testing "order equals node-count"
    (let [g (jaal/from-edges :directed [[1 2] [2 3]])]
      (is (= 3 (jaal/order g)))
      (is (= (jaal/order g) (jaal/node-count g)))))

  (testing "edge-count handles directed, bidirectional, undirected, and self-loops"
    (is (= 0 (jaal/edge-count (jaal/directed))))
    (is (= 2 (jaal/edge-count (jaal/from-edges :directed [[1 2 10] [2 1 20]]))))
    (is (= 1 (jaal/edge-count (jaal/from-edges :directed [[1 1 5]]))))
    (is (= 1 (jaal/edge-count (jaal/from-edges :undirected [[1 2 10]]))))
    (is (= 2 (jaal/edge-count (jaal/from-edges :undirected [[1 2 10] [1 1 5]])))))

  (testing "transpose reverses directed edges in O(1) and is no-op for undirected"
    (let [dg (jaal/from-edges :directed [[1 2 5] [2 3 7]])
          dt (jaal/transpose dg)
          ug (jaal/from-edges :undirected [[1 2 5]])]
      (is (= {1 5} (jaal/out-edges dt 2)))
      (is (= {2 7} (jaal/out-edges dt 3)))
      (is (= dg (jaal/transpose dt)))
      (is (= ug (jaal/transpose ug))))))

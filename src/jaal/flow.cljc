(ns jaal.flow
  "Unified entry point for Maximum Flow, Minimum Cut, and Minimum-Cost Flow
   algorithms."
  (:require [jaal.flow.max-flow :as max-flow-ns]
            [jaal.flow.min-cost :as min-cost]
            [jaal.flow.min-cut :as min-cut]))

;; Maximum Flow
(def max-flow max-flow-ns/max-flow)
(def edmonds-karp max-flow-ns/edmonds-karp)
(def dinic max-flow-ns/dinic)
(def push-relabel max-flow-ns/push-relabel)
(def extract-min-cut max-flow-ns/extract-min-cut)

;; Minimum Cut
(def s-t-min-cut min-cut/s-t-min-cut)
(def stoer-wagner min-cut/stoer-wagner)
(def karger-stein min-cut/karger-stein)
(def gomory-hu-tree min-cut/gomory-hu-tree)
(def min-cut-query min-cut/min-cut-query)

;; Minimum-Cost Flow
(def successive-shortest-path min-cost/successive-shortest-path)
(def network-simplex min-cost/network-simplex)

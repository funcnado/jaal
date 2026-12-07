(ns jaal.community
  "Unified entry point for Community Detection algorithms, quality metrics,
   and partition utilities."
  (:require [jaal.community.clique-percolation :as cpm]
            [jaal.community.fluid :as fluid]
            [jaal.community.girvan-newman :as gn]
            [jaal.community.infomap :as infomap]
            [jaal.community.label-propagation :as lpa]
            [jaal.community.leiden :as leiden]
            [jaal.community.local :as local]
            [jaal.community.louvain :as louvain]
            [jaal.community.metrics :as metrics]
            [jaal.community.walktrap :as walktrap]))

;; =============================================================================
;; Partition Inspection & Manipulation Helpers
;; =============================================================================

(defn for-node
  "Returns the community ID assigned to `node` in `partition`, or `nil`."
  [partition node]
  (get-in partition [:assignments node]))

(defn nodes-in
  "Returns the set of nodes belonging to community `comm-id` (or `#{}`)."
  [partition comm-id]
  (get-in partition [:communities comm-id] #{}))

(defn sizes
  "Returns `{comm-id node-count}` for all communities in `partition`."
  [partition]
  (reduce-kv (fn [m cid ns] (assoc m cid (count ns))) {} (:communities partition)))

(defn largest
  "Returns the node set `#{...}` of the largest community in `partition`, or `nil`."
  [partition]
  (when (seq (:communities partition))
    (reduce (fn [best ns] (if (> (count ns) (count best)) ns best))
            #{}
            (vals (:communities partition)))))

(defn merge-communities
  "Merges communities `cid-a` and `cid-b` in `partition`, returning a freshly
   normalized partition."
  [partition cid-a cid-b]
  (let [asgn' (reduce-kv (fn [m u c]
                           (assoc m u (if (= c cid-b) cid-a c)))
                         {}
                         (:assignments partition))]
    (metrics/normalize-partition asgn')))

;; =============================================================================
;; Metrics Re-exports
;; =============================================================================

(def normalize-partition metrics/normalize-partition)
(def modularity metrics/modularity)
(def nmi metrics/nmi)
(def density metrics/density)
(def community-density metrics/community-density)
(def average-community-density metrics/average-community-density)
(def triangles-per-node metrics/triangles-per-node)
(def count-triangles metrics/count-triangles)
(def clustering-coefficient metrics/clustering-coefficient)
(def average-clustering-coefficient metrics/average-clustering-coefficient)
(def transitivity metrics/transitivity)

;; =============================================================================
;; Community Detection Algorithm Re-exports
;; =============================================================================

(def label-propagation lpa/detect)
(def louvain louvain/detect)
(def louvain-hierarchical louvain/detect-hierarchical)
(def leiden leiden/detect)
(def leiden-hierarchical leiden/detect-hierarchical)
(def walktrap walktrap/detect)
(def walktrap-hierarchical walktrap/detect-hierarchical)
(def infomap infomap/detect)
(def girvan-newman gn/detect)
(def girvan-newman-hierarchical gn/detect-hierarchical)
(def clique-percolation cpm/detect-overlapping)
(def overlapping->partition cpm/to-partition)
(def fluid-communities fluid/detect)
(def local-community local/detect)

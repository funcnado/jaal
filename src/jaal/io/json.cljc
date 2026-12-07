(ns jaal.io.json
  "Zero-dependency JSON data-shape adapters for popular graph ecosystems:
   - D3.js force-directed format (`to-d3` / `from-d3`)
   - Cytoscape.js format (`to-cytoscape` / `from-cytoscape`)
   - Vis.js Network format (`to-vis` / `from-vis`)
   - NetworkX node-link format (`to-networkx` / `from-networkx`)

   Produces and consumes plain Clojure maps/vectors so callers can serialize
   with any JSON library (`clojure.data.json`, `charred`, `jsonista`, `js/JSON`)."
  (:require [jaal.io.list :as io-list]
            [jaal.model :as model]))

(defn- node-data-map
  [u data]
  (if (map? data)
    (assoc data :id u)
    (cond-> {:id u}
      (some? data) (assoc :data data))))

(defn- extract-node-payload
  [m]
  (if (contains? m :data)
    (:data m)
    (let [rest-m (dissoc m :id)]
      (when (seq rest-m) rest-m))))

;; =============================================================================
;; D3.js Force-Directed Format: {:nodes [...] :links [...]}
;; =============================================================================

(defn to-d3
  "Converts `g` to D3.js force-graph data `{:nodes [{:id ...}] :links [{:source :target :value}]}`."
  [g]
  {:nodes (mapv (fn [[u data]] (node-data-map u data)) (:nodes g))
   :links (mapv (fn [[u v w]]
                  (cond-> {:source u :target v}
                    (some? w) (assoc :value w)))
                (io-list/to-edge-list g))})

(defn from-d3
  "Reconstructs a `Graph` of `kind` (default `:undirected`) from D3.js data."
  ([data] (from-d3 :undirected data))
  ([kind {:keys [nodes links]}]
   (let [g0 (reduce (fn [g nm] (model/add-node g (:id nm) (extract-node-payload nm)))
                    (model/new-graph kind)
                    nodes)]
     (reduce (fn [g lm]
               (model/add-edge g (:source lm) (:target lm)
                               (get lm :value (get lm :weight 1))))
             g0
             links))))

;; =============================================================================
;; Cytoscape.js Format: {:elements {:nodes [{:data {...}}] :edges [{:data {...}}]}}
;; =============================================================================

(defn to-cytoscape
  "Converts `g` to Cytoscape.js elements data."
  [g]
  {:elements
   {:nodes (mapv (fn [[u data]] {:data (node-data-map u data)}) (:nodes g))
    :edges (vec (map-indexed
                 (fn [idx [u v w]]
                   {:data (cond-> {:id (str "e" idx) :source u :target v}
                            (some? w) (assoc :weight w))})
                 (io-list/to-edge-list g)))}})

(defn from-cytoscape
  "Reconstructs a `Graph` of `kind` (default `:undirected`) from Cytoscape.js data."
  ([data] (from-cytoscape :undirected data))
  ([kind data]
   (let [{:keys [nodes edges]} (get data :elements data)
         g0 (reduce (fn [g entry]
                      (let [dm (:data entry)]
                        (model/add-node g (:id dm) (extract-node-payload dm))))
                    (model/new-graph kind)
                    nodes)]
     (reduce (fn [g entry]
               (let [dm (:data entry)]
                 (model/add-edge g (:source dm) (:target dm) (get dm :weight 1))))
             g0
             edges))))

;; =============================================================================
;; Vis.js Network Format: {:nodes [...] :edges [{:from :to :value}]}
;; =============================================================================

(defn to-vis
  "Converts `g` to Vis.js Network data `{:nodes [...] :edges [...]}`."
  [g]
  {:nodes (mapv (fn [[u data]]
                  (cond-> {:id u :label (if (some? data) (str data) (str u))}
                    (some? data) (assoc :data data)))
                (:nodes g))
   :edges (mapv (fn [[u v w]]
                  (cond-> {:from u :to v}
                    (some? w) (assoc :value w :label (str w))
                    (model/directed? g) (assoc :arrows "to")))
                (io-list/to-edge-list g))})

(defn from-vis
  "Reconstructs a `Graph` of `kind` (default `:undirected`) from Vis.js data."
  ([data] (from-vis :undirected data))
  ([kind {:keys [nodes edges]}]
   (let [g0 (reduce (fn [g nm]
                      (model/add-node g (:id nm) (get nm :data (:label nm))))
                    (model/new-graph kind)
                    nodes)]
     (reduce (fn [g em]
               (model/add-edge g (:from em) (:to em)
                               (get em :value (get em :weight 1))))
             g0
             edges))))

;; =============================================================================
;; NetworkX Node-Link Format: {:directed bool :multigraph false :nodes [...] :links [...]}
;; =============================================================================

(defn to-networkx
  "Converts `g` to NetworkX `node_link_data` format."
  [g]
  {:directed   (model/directed? g)
   :multigraph false
   :graph      {}
   :nodes      (mapv (fn [[u data]] (node-data-map u data)) (:nodes g))
   :links      (mapv (fn [[u v w]]
                       (cond-> {:source u :target v}
                         (some? w) (assoc :weight w)))
                     (io-list/to-edge-list g))})

(defn from-networkx
  "Reconstructs a `Graph` from NetworkX `node_link_data` (automatically respects
   `:directed` boolean)."
  [{:keys [directed nodes links]}]
  (let [kind (if directed :directed :undirected)
        g0   (reduce (fn [g nm] (model/add-node g (:id nm) (extract-node-payload nm)))
                     (model/new-graph kind)
                     nodes)]
    (reduce (fn [g lm]
              (model/add-edge g (:source lm) (:target lm) (get lm :weight 1)))
            g0
            links)))

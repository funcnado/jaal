(ns jaal.io.graphml
  "Pure `.cljc`, zero-dependency GraphML 1.0 XML serializer and parser for `Graph`.

   Supports directed/undirected `<graph edgedefault=\"...\">`, `<key>`
   attribute declarations, `<node>` elements with `<data>` payloads, and
   `<edge>` elements with `<data>` weights/attributes."
  (:require [clojure.string :as str]
            [jaal.io.list :as io-list]
            [jaal.model :as model]))

;; =============================================================================
;; XML Escaping / Unescaping
;; =============================================================================

(defn- xml-escape
  [s]
  (-> (str s)
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")
      (str/replace "'" "&apos;")))

(defn- xml-unescape
  [s]
  (-> s
      (str/replace "&apos;" "'")
      (str/replace "&quot;" "\"")
      (str/replace "&gt;" ">")
      (str/replace "&lt;" "<")
      (str/replace "&amp;" "&")))

;; =============================================================================
;; Serializer
;; =============================================================================

(defn serialize
  "Serializes `g` to a valid GraphML 1.0 XML string.

   `opts` (optional map):
   - `:graph-id`   — XML `id` of `<graph>` element (default `\"G\"`)
   - `:node-label` — `(fn [id data])` returning string (or `nil`) for `<data key=\"label\">`
   - `:edge-value` — `(fn [u v data])` returning string (or `nil`) for `<data key=\"weight\">`"
  ([g] (serialize g {}))
  ([g opts]
   (let [gid        (get opts :graph-id "G")
         edgedef    (if (model/directed? g) "directed" "undirected")
         node-label (get opts :node-label (fn [_ data] (when (some? data) (str data))))
         edge-value (get opts :edge-value (fn [_ _ data] (when (some? data) (str data))))
         header     ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                     "<graphml xmlns=\"http://graphml.graphdrawing.org/xmlns\">"
                     "  <key id=\"label\" for=\"node\" attr.name=\"label\" attr.type=\"string\"/>"
                     "  <key id=\"weight\" for=\"edge\" attr.name=\"weight\" attr.type=\"double\"/>"
                     (str "  <graph id=\"" (xml-escape gid) "\" edgedefault=\"" edgedef "\">")]
         node-lines (mapcat
                     (fn [[u data]]
                       (let [lbl (node-label u data)]
                         (if (some? lbl)
                           [(str "    <node id=\"" (xml-escape u) "\">")
                            (str "      <data key=\"label\">" (xml-escape lbl) "</data>")
                            "    </node>"]
                           [(str "    <node id=\"" (xml-escape u) "\"/>")])))
                     (:nodes g))
         edge-lines (mapcat
                     (fn [[idx [u v data]]]
                       (let [ev (edge-value u v data)]
                         (if (some? ev)
                           [(str "    <edge id=\"e" idx "\" source=\"" (xml-escape u)
                                 "\" target=\"" (xml-escape v) "\">")
                            (str "      <data key=\"weight\">" (xml-escape ev) "</data>")
                            "    </edge>"]
                           [(str "    <edge id=\"e" idx "\" source=\"" (xml-escape u)
                                 "\" target=\"" (xml-escape v) "\"/>")])))
                     (map-indexed vector (io-list/to-edge-list g)))]
     (str/join "\n" (concat header node-lines edge-lines ["  </graph>" "</graphml>"])))))

;; =============================================================================
;; Pure .cljc GraphML Parser
;; =============================================================================

(defn- parse-attrs
  [attr-str]
  (reduce (fn [m [_ k v]]
            (assoc m k (xml-unescape v)))
          {}
          (re-seq #"([A-Za-z_][A-Za-z0-9_.:-]*)\s*=\s*\"([^\"]*)\"" (or attr-str ""))))

(defn- parse-data-children
  [inner-xml]
  (reduce (fn [m [_ k v]]
            (assoc m k (xml-unescape (str/trim v))))
          {}
          (re-seq #"<data\b[^>]*\bkey=\"([^\"]+)\"[^>]*>([\s\S]*?)</data>" (or inner-xml ""))))

(defn- parse-scalar
  [s]
  (condp re-matches s
    #"-?\d+"
    #?(:clj  (Long/parseLong s)
       :cljs (js/parseInt s 10))

    #"-?\d+\.\d+"
    #?(:clj  (Double/parseDouble s)
       :cljs (js/parseFloat s))

    s))

(defn parse
  "Parses a GraphML XML string into a `jaal.model/Graph`.

   Reads `edgedefault` (`\"directed\"` or `\"undirected\"`) from `<graph>`,
   `<node>` elements (with optional `<data>` children), and `<edge>` elements
   (with optional `<data>` weights/attributes).

   `opts` (optional map):
   - `:node-id-fn`   — converts XML `id` string to node ID (default parses numbers or keeps string)
   - `:node-data-fn` — converts `{key val}` data map of a node to node data
                       (default extracts `\"label\"` if sole key, or map, or `nil`)
   - `:edge-data-fn` — converts `{key val}` data map of an edge to edge data
                       (default extracts parsed `\"weight\"`, or `1`)"
  ([xml-str] (parse xml-str {}))
  ([xml-str opts]
   (let [node-id-fn   (get opts :node-id-fn parse-scalar)
         node-data-fn (get opts :node-data-fn
                           (fn [dm]
                             (cond
                               (empty? dm) nil
                               (and (= 1 (count dm)) (contains? dm "label")) (get dm "label")
                               :else dm)))
         edge-data-fn (get opts :edge-data-fn
                           (fn [dm]
                             (if-let [w (get dm "weight")]
                               (parse-scalar w)
                               (if (seq dm) dm 1))))
         ;; Detect directed vs undirected from <graph edgedefault="...">
         graph-match  (re-find #"<graph\b([^>]*)>" xml-str)
         graph-attrs  (parse-attrs (second graph-match))
         kind         (if (= "undirected" (get graph-attrs "edgedefault"))
                        :undirected
                        :directed)
         ;; Parse <node .../> and <node ...>...</node>
         node-matches (re-seq #"<node\b([^>]*?)(?:/>|>([\s\S]*?)</node>)" xml-str)
         g1           (reduce (fn [g [_ attr-s inner-s]]
                                (let [attrs (parse-attrs attr-s)
                                      id-s  (get attrs "id")]
                                  (if (some? id-s)
                                    (model/add-node g
                                                    (node-id-fn id-s)
                                                    (node-data-fn (parse-data-children inner-s)))
                                    g)))
                              (model/new-graph kind)
                              node-matches)
         ;; Parse <edge .../> and <edge ...>...</edge>
         edge-matches (re-seq #"<edge\b([^>]*?)(?:/>|>([\s\S]*?)</edge>)" xml-str)]
     (reduce (fn [g [_ attr-s inner-s]]
               (let [attrs (parse-attrs attr-s)
                     src   (get attrs "source")
                     dst   (get attrs "target")]
                 (if (and (some? src) (some? dst))
                   (model/add-edge g
                                   (node-id-fn src)
                                   (node-id-fn dst)
                                   (edge-data-fn (parse-data-children inner-s)))
                   g)))
             g1
             edge-matches))))

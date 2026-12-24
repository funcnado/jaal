(ns jaal.io.tgf
  "Trivial Graph Format (TGF) pure `.cljc` serializer and parser.

   Format:
   ```
   node_id [optional label]
   ...
   #
   src_id dst_id [optional edge label/weight]
   ...
   ```"
  (:require [clojure.string :as str]
            [jaal.io.list :as io-list]
            [jaal.model :as model]))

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

(defn serialize
  "Serializes `g` to a Trivial Graph Format (TGF) string.

   `opts` (optional map):
   - `:node-label` — `(fn [id data])` returning optional label string (default `(when (some? data) (str data))`)
   - `:edge-label` — `(fn [u v data])` returning optional label string (default `(when (some? data) (str data))`)"
  ([g] (serialize g {}))
  ([g opts]
   (model/ensure-graph! g "io.tgf/serialize")
   (let [node-lbl  (get opts :node-label (fn [_ data] (when (some? data) (str data))))
         edge-lbl  (get opts :edge-label (fn [_ _ data] (when (some? data) (str data))))
         node-rows (for [[u data] (:nodes g)]
                     (let [lbl (node-lbl u data)]
                       (if (and (some? lbl) (not (str/blank? lbl)))
                         (str u " " lbl)
                         (str u))))
         edge-rows (for [[u v data] (io-list/to-edge-list g)]
                     (let [lbl (edge-lbl u v data)]
                       (if (and (some? lbl) (not (str/blank? lbl)))
                         (str u " " v " " lbl)
                         (str u " " v))))]
     (str/join "\n" (concat node-rows ["#"] edge-rows)))))

(defn parse
  "Parses a TGF string into a `Graph` of `kind` (`:directed` or `:undirected`).

   `opts` (optional map):
   - `:node-id-fn`   — parses node ID token (default parses integers/floats or keeps string)
   - `:node-data-fn` — parses node label string (default identity)
   - `:edge-data-fn` — parses edge label string (default parses numbers or keeps string)"
  ([kind s] (parse kind s {}))
  ([kind s opts]
   (let [node-id-fn   (get opts :node-id-fn parse-scalar)
         node-data-fn (get opts :node-data-fn identity)
         edge-data-fn (get opts :edge-data-fn parse-scalar)
         lines        (->> (str/split-lines s)
                           (map str/trim)
                           (remove str/blank?))]
     (loop [rem     lines
            in-edge false
            g       (model/new-graph kind)]
       (if-let [line (first rem)]
         (cond
           (and (not in-edge) (= "#" line))
           (recur (next rem) true g)

           (not in-edge)
           (let [[id-tok lbl] (str/split line #"\s+" 2)
                 u            (node-id-fn id-tok)
                 data         (when (some? lbl) (node-data-fn lbl))]
             (recur (next rem) false (model/add-node g u data)))

           :else
           (let [[u-tok v-tok lbl] (str/split line #"\s+" 3)]
             (if (and u-tok v-tok)
               (let [u    (node-id-fn u-tok)
                     v    (node-id-fn v-tok)
                     data (if (some? lbl) (edge-data-fn lbl) 1)]
                 (recur (next rem) true (model/add-edge g u v data)))
               (recur (next rem) true g))))
         g)))))

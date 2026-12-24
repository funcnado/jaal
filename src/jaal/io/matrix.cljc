(ns jaal.io.matrix
  "Adjacency matrix conversion and CSV/whitespace text serialization for `Graph`."
  (:require [clojure.string :as str]
            [jaal.model :as model]))

(defn to-matrix
  "Converts `g` into `{:kind k, :nodes [n0 n1 ...], :matrix [[w00 w01 ...] ...]}`.

   `opts` (optional map):
   - `:nodes`  — explicit ordered vector of node IDs (defaults to `(vec (keys (:nodes g)))`)
   - `:absent` — value placed where no edge exists (default `0`)"
  ([g] (to-matrix g {}))
  ([g opts]
   (model/ensure-graph! g "io.matrix/to-matrix")
   (let [nodes  (vec (get opts :nodes (keys (:nodes g))))
         absent (get opts :absent 0)
         out    (:out-edges g)
         mat    (mapv (fn [u]
                        (let [nbrs (get out u {})]
                          (mapv (fn [v] (get nbrs v absent)) nodes)))
                      nodes)]
     {:kind   (:kind g)
      :nodes  nodes
      :matrix mat})))

(defn from-matrix
  "Builds a `Graph` of `kind` (`:directed` or `:undirected`) from an `n x n`
   adjacency matrix `matrix`.

   `opts` (optional map):
   - `:nodes`   — node ID vector of length `n` (defaults to `0..n-1`)
   - `:absent?` — predicate identifying missing edges (default `#(or (nil? %) (zero? %))`)"
  ([kind matrix] (from-matrix kind matrix {}))
  ([kind matrix opts]
   (let [rows    (mapv vec matrix)
         n       (count rows)
         nodes   (vec (get opts :nodes (range n)))
         absent? (get opts :absent? #(or (nil? %) (and (number? %) (zero? %))))
         dir?    (= :directed kind)
         g0      (reduce (fn [g u] (model/add-node g u)) (model/new-graph kind) nodes)]
     (reduce (fn [g i]
               (let [u   (nth nodes i)
                     row (nth rows i)
                     js  (if dir? (range n) (range i n))]
                 (reduce (fn [acc j]
                           (let [w (nth row j)]
                             (if (absent? w)
                               acc
                               (model/add-edge acc u (nth nodes j) w))))
                         g
                         js)))
             g0
             (range n)))))

(defn serialize
  "Serializes `g`'s adjacency matrix to a delimiter-separated string (default CSV `,`).
   `opts`: `:delimiter` (default `\",\"`), `:nodes`, `:absent` (default `0`)."
  ([g] (serialize g {}))
  ([g opts]
   (let [delim (get opts :delimiter ",")
         {:keys [matrix]} (to-matrix g opts)]
     (str/join "\n" (map #(str/join delim %) matrix)))))

(defn- parse-num
  [s]
  (let [t (str/trim s)]
    (condp re-matches t
      #"-?\d+"
      #?(:clj  (Long/parseLong t)
         :cljs (js/parseInt t 10))

      #"-?\d+\.\d+"
      #?(:clj  (Double/parseDouble t)
         :cljs (js/parseFloat t))

      t)))

(defn parse
  "Parses a delimiter-separated adjacency matrix string into a `Graph` of `kind`.
   `opts`: `:delimiter` (default `#\"[,\\s]+\"`), `:nodes`, `:absent?`."
  ([kind s] (parse kind s {}))
  ([kind s opts]
   (let [delim    (get opts :delimiter #"[,\s]+")
         split-re (if (string? delim) (re-pattern delim) delim)
         lines    (->> (str/split-lines s)
                       (map str/trim)
                       (remove str/blank?))
         matrix   (mapv (fn [line] (mapv parse-num (str/split line split-re))) lines)]
     (from-matrix kind matrix opts))))

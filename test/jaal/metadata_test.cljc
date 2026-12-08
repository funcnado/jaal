(ns jaal.metadata-test
  #?(:clj
     (:require [clojure.string :as str]
               [clojure.test :refer [deftest is testing]]
               [jaal.approximate]
               [jaal.community]
               [jaal.connectivity]
               [jaal.core]
               [jaal.dag]
               [jaal.flow]
               [jaal.mst]
               [jaal.multi]
               [jaal.pathfinding]
               [jaal.property]
               [jaal.transform]
               [jaal.traversal])))

#?(:clj
   (def ^:private facade-namespaces
     '[jaal.approximate
       jaal.core
       jaal.connectivity
       jaal.mst
       jaal.flow
       jaal.property
       jaal.dag
       jaal.multi
       jaal.pathfinding
       jaal.community
       jaal.transform
       jaal.traversal]))

#?(:clj
   (defn- generated-record-ctor?
     [sym]
     (let [n (name sym)]
       (or (str/starts-with? n "->")
           (str/starts-with? n "map->")
           (str/starts-with? n "__->")))))

#?(:clj
   (deftest facade-vars-have-doc-and-arglists-test
     (doseq [ns-sym facade-namespaces]
       (testing (str ns-sym " public vars carry :doc and :arglists")
         (doseq [[sym v] (sort-by key (ns-publics ns-sym))
                 :when   (not (generated-record-ctor? sym))]
           (let [m (meta v)]
             (is (string? (:doc m))
                 (str "Missing :doc on " ns-sym "/" sym))
             (when (fn? @v)
               (is (seq (:arglists m))
                   (str "Missing :arglists on " ns-sym "/" sym)))))))))

(ns jaal-oracle.dag-traversal-oracle-test
  "Differential oracle tests comparing `jaal.dag` and `jaal.traversal` against
   JGraphT 1.5.3."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.core :as jaal]
            [jaal.dag :as dag]
            [jaal.traversal :as trav])
  (:import [org.jgrapht.alg.lca NaiveLCAFinder]
           [org.jgrapht.alg.shortestpath DagAllPathsCounter]
           [org.jgrapht.traverse BreadthFirstIterator DepthFirstIterator TopologicalOrderIterator]))

(defn- valid-topological-order?
  [gr order]
  (let [pos (zipmap order (range))]
    (and (= (set order) (set (keys (:nodes gr))))
         (= (count order) (jaal/order gr))
         (every? (fn [[u nbrs]]
                   (every? (fn [v] (< (get pos u) (get pos v))) (keys nbrs)))
                 (:out-edges gr)))))

(defspec dag-lca-matches-jgrapht 60
  (prop/for-all [gr (g/gen-dag 2 14 30 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          d      (dag/from-graph gr)
          jg-lca (NaiveLCAFinder. jg)
          ns     (keys (:nodes gr))]
      (every? (fn [u]
                (every? (fn [v]
                          (= (dag/lowest-common-ancestors d u v)
                             (set (.getLCASet jg-lca u v))))
                        ns))
              ns))))

(defspec dag-path-count-matches-jgrapht 60
  (prop/for-all [gr (g/gen-dag 2 14 30 (gen/return 1))]
    (let [jg (bridge/jaal->jgrapht gr)
          d  (dag/from-graph gr)
          ns (keys (:nodes gr))]
      (every? (fn [u]
                (every? (fn [v]
                          (= (bigint (dag/path-count d u v))
                             (bigint (DagAllPathsCounter/countAllPaths jg u v))))
                        ns))
              ns))))

(defspec topological-sort-and-traversals-match-jgrapht 80
  (prop/for-all [gr (g/gen-dag 1 18 35 (gen/return 1))]
    (let [jg      (bridge/jaal->jgrapht gr)
          d       (dag/from-graph gr)
          j-ts    (trav/topological-sort gr)
          d-ts    (dag/topological-sort d)
          jg-ts   (vec (iterator-seq (TopologicalOrderIterator. jg)))
          j-bfs   (set (trav/bfs gr 0))
          j-dfs   (set (trav/dfs gr 0))
          jg-bfs  (set (iterator-seq (BreadthFirstIterator. jg 0)))
          jg-dfs  (set (iterator-seq (DepthFirstIterator. jg 0)))]
      (and (valid-topological-order? gr j-ts)
           (valid-topological-order? gr d-ts)
           (valid-topological-order? gr jg-ts)
           (= j-bfs j-dfs jg-bfs jg-dfs)))))

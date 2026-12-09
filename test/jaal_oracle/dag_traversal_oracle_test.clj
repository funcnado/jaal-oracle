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
  (:import [org.jgrapht.alg TransitiveClosure TransitiveReduction]
           [org.jgrapht.alg.lca NaiveLCAFinder]
           [org.jgrapht.alg.shortestpath BellmanFordShortestPath DagAllPathsCounter
            DijkstraShortestPath]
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

(defspec dag-transitive-closure-and-reduction-match-jgrapht 60
  (prop/for-all [gr (g/gen-dag 1 12 25 (gen/return 1))]
    (let [d           (dag/from-graph! gr)
          j-tc        (dag/transitive-closure d)
          j-tr        (dag/transitive-reduction d)
          jg-tc       (bridge/jaal->jgrapht gr)
          jg-tr       (bridge/jaal->jgrapht gr)
          _           (.closeSimpleDirectedGraph TransitiveClosure/INSTANCE jg-tc)
          _           (.reduce TransitiveReduction/INSTANCE jg-tr)
          j-tc-edges  (set (for [[u nbrs] (:out-edges (dag/to-graph j-tc)) v (keys nbrs)] [u v]))
          jg-tc-edges (set (for [e (.edgeSet jg-tc)] [(.getEdgeSource jg-tc e) (.getEdgeTarget jg-tc e)]))
          j-tr-edges  (set (for [[u nbrs] (:out-edges (dag/to-graph j-tr)) v (keys nbrs)] [u v]))
          jg-tr-edges (set (for [e (.edgeSet jg-tr)] [(.getEdgeSource jg-tr e) (.getEdgeTarget jg-tr e)]))]
      (and (dag/dag? j-tc)
           (dag/dag? j-tr)
           (= j-tc-edges jg-tc-edges)
           (= j-tr-edges jg-tr-edges)))))

(defspec dag-shortest-path-and-semiring-match-jgrapht 60
  (prop/for-all [gr (g/gen-dag 2 12 28 (gen/choose -10 20))]
    (let [d     (dag/from-graph! gr)
          jg    (bridge/jaal->jgrapht gr)
          src   0
          dst   (dec (jaal/order gr))
          j-sp  (dag/shortest-path d src dst)
          jg-sp (.getPath (BellmanFordShortestPath. jg) src dst)
          ;; Also verify max-product reliability semiring against -log(p) Dijkstra in JGraphT
          prob-edges (for [[u nbrs] (:out-edges gr) [v w] nbrs]
                       [u v (/ (double (+ 11 w)) 32.0)])
          prob-dag   (dag/from-edges! prob-edges)
          log-g      (jaal/from-edges :directed
                                      (for [[u v p] prob-edges]
                                        [u v (- (Math/log p))]))
          jg-log     (bridge/jaal->jgrapht log-g)
          rel-sp     (dag/shortest-path prob-dag src dst {:zero 1.0 :add * :compare #(compare %2 %1)})
          jg-rel     (when (and (.containsVertex jg-log src) (.containsVertex jg-log dst))
                       (.getPath (DijkstraShortestPath. jg-log) src dst))]
      (and (if (nil? jg-sp)
             (nil? j-sp)
             (and (some? j-sp) (bridge/approx= (:weight j-sp) (.getWeight jg-sp))))
           (if (nil? jg-rel)
             (nil? rel-sp)
             (and (some? rel-sp)
                  (bridge/approx= (:weight rel-sp) (Math/exp (- (.getWeight jg-rel))) 1e-5)))))))

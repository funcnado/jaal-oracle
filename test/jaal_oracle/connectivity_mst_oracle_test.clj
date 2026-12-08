(ns jaal-oracle.connectivity-mst-oracle-test
  "Differential oracle tests comparing `jaal.connectivity` and `jaal.mst` against
   JGraphT 1.5.3."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.mst :as mst])
  (:import [org.jgrapht.alg.connectivity BiconnectivityInspector ConnectivityInspector
            GabowStrongConnectivityInspector KosarajuStrongConnectivityInspector]
           [org.jgrapht.alg.scoring Coreness]
           [org.jgrapht.alg.spanning BoruvkaMinimumSpanningTree KruskalMinimumSpanningTree
            PrimMinimumSpanningTree]))

(defspec connected-components-match-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 1 18 35 (gen/return 1)))]
    (let [jg      (bridge/jaal->jgrapht gr)
          j-comps (set (map set (conn/weakly-connected-components gr)))
          jg-ci   (ConnectivityInspector. jg)
          jg-cs   (set (map set (.connectedSets jg-ci)))]
      (and (= j-comps jg-cs)
           (= (conn/connected? gr) (.isConnected jg-ci))))))

(defspec tarjan-and-kosaraju-sccs-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :directed 1 18 40 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          j-tar  (set (map set (conn/tarjan gr)))
          j-kos  (set (map set (conn/kosaraju gr)))
          jg-gab (set (map set (.stronglyConnectedSets (GabowStrongConnectivityInspector. jg))))
          jg-kos (set (map set (.stronglyConnectedSets (KosarajuStrongConnectivityInspector. jg))))]
      (= j-tar j-kos jg-gab jg-kos))))

(defspec bridges-and-articulation-points-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 18 35 (gen/return 1))]
    (let [jg       (bridge/jaal->jgrapht gr)
          {:keys [bridges articulation-points]} (conn/bridges-and-articulation-points gr)
          j-brs    (set (map set bridges))
          jg-bi    (BiconnectivityInspector. jg)
          jg-brs   (set (map (fn [e] #{(.getEdgeSource jg e) (.getEdgeTarget jg e)})
                             (.getBridges jg-bi)))
          jg-aps   (set (.getCutpoints jg-bi))]
      (and (= j-brs jg-brs)
           (= articulation-points jg-aps)))))

(defspec k-core-and-degeneracy-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 18 40 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          j-cn   (conn/core-numbers gr)
          j-deg  (conn/degeneracy gr)
          jg-cor (Coreness. jg)
          jg-cn  (into {} (.getScores jg-cor))
          jg-deg (.getDegeneracy jg-cor)
          k-val  (max 1 (quot jg-deg 2))
          j-kc   (set (keys (:nodes (conn/k-core gr k-val))))
          jg-kc  (set (for [[u c] jg-cn :when (>= c k-val)] u))]
      (and (= j-cn jg-cn)
           (= j-deg jg-deg)
           (= j-kc jg-kc)))))

(defspec kruskal-prim-boruvka-mst-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 18 40 (gen/choose 1 50))]
    (let [jg   (bridge/jaal->jgrapht gr)
          j-k  (mst/kruskal gr)
          j-p  (mst/prim gr)
          j-b  (mst/boruvka gr)
          jg-k (.getSpanningTree (KruskalMinimumSpanningTree. jg))
          jg-p (.getSpanningTree (PrimMinimumSpanningTree. jg))
          jg-b (.getSpanningTree (BoruvkaMinimumSpanningTree. jg))]
      (and (bridge/approx= (:total-weight j-k) (.getWeight jg-k))
           (bridge/approx= (:total-weight j-p) (.getWeight jg-p))
           (bridge/approx= (:total-weight j-b) (.getWeight jg-b))
           (= (count (:edges j-k)) (.size (.getEdges jg-k)))
           (= (count (:edges j-p)) (.size (.getEdges jg-p)))
           (= (count (:edges j-b)) (.size (.getEdges jg-b)))))))

(defspec maximum-spanning-tree-matches-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 18 40 (gen/choose 1 50))]
    (let [neg-gr (reduce (fn [acc [u v w]] (jaal/add-edge acc u v (- w)))
                         (reduce jaal/add-node (jaal/undirected) (keys (:nodes gr)))
                         (for [[u nbrs] (:out-edges gr) [v w] nbrs :when (< u v)] [u v w]))
          jg-neg (bridge/jaal->jgrapht neg-gr)
          j-max  (mst/maximum-spanning-tree gr)
          jg-min (.getSpanningTree (KruskalMinimumSpanningTree. jg-neg))]
      (and (bridge/approx= (:total-weight j-max) (- (.getWeight jg-min)))
           (= (count (:edges j-max)) (.size (.getEdges jg-min)))))))

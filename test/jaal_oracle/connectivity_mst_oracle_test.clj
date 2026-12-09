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
            [jaal.dag :as dag]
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

(defspec condensation-matches-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :directed 1 18 40 (gen/return 1))]
    (let [jg      (bridge/jaal->jgrapht gr)
          {:keys [dag]} (conn/condensation gr)
          c-graph (dag/to-graph dag)
          jg-cond (.getCondensation (GabowStrongConnectivityInspector. jg))
          j-nodes (set (for [sid (dag/nodes dag)]
                         (set (:nodes (dag/node-data dag sid)))))
          jg-nodes (set (for [sub (.vertexSet jg-cond)]
                          (set (.vertexSet sub))))
          j-edges (set (for [[su nbrs] (:out-edges c-graph)
                             sv        (keys nbrs)]
                         [(set (:nodes (dag/node-data dag su)))
                          (set (:nodes (dag/node-data dag sv)))]))
          jg-edges (set (for [e (.edgeSet jg-cond)]
                          [(set (.vertexSet (.getEdgeSource jg-cond e)))
                           (set (.vertexSet (.getEdgeTarget jg-cond e)))]))]
      (and (dag/dag? dag)
           (= j-nodes jg-nodes)
           (= j-edges jg-edges)))))

(defspec biconnected-components-and-block-cut-tree-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 18 35 (gen/return 1))]
    (let [jg        (bridge/jaal->jgrapht gr)
          j-blocks  (set (conn/biconnected-components gr))
          {:keys [tree blocks cut-vertices]} (conn/block-cut-tree gr)
          jg-bi     (BiconnectivityInspector. jg)
          ;; JGraphT includes isolated 1-vertex graphs as blocks; Jaal follows NetworkX (>= 1 edge)
          jg-blocks (set (keep (fn [b]
                                 (when (pos? (.size (.edgeSet b)))
                                   (set (.vertexSet b))))
                               (.getBlocks jg-bi)))
          jg-cuts   (set (.getCutpoints jg-bi))
          j-bct-edges (set (for [[u nbrs] (:out-edges tree)
                                 v        (keys nbrs)
                                 :when    (= :cut (first u))]
                             [(second u) (nth blocks (second v))]))
          expected-bct-edges (set (for [b jg-blocks
                                        v b
                                        :when (contains? jg-cuts v)]
                                    [v b]))]
      (and (= j-blocks jg-blocks)
           (= cut-vertices jg-cuts)
           (= j-bct-edges expected-bct-edges)))))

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

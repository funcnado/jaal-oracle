(ns jaal-oracle.csr-oracle-test
  "Differential oracle tests comparing `jaal.csr/CSRGraph` fast paths directly
   against JGraphT 1.5.3 across traversal, pathfinding, connectivity, flow,
   centrality, and community metrics."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.centrality :as cent]
            [jaal.community :as comm]
            [jaal.connectivity :as conn]
            [jaal.csr :as csr]
            [jaal.flow :as flow]
            [jaal.link-prediction :as lp]
            [jaal.pathfinding :as pf]
            [jaal.traversal :as trav])
  (:import [org.jgrapht GraphMetrics]
           [org.jgrapht.alg StoerWagnerMinimumCut]
           [org.jgrapht.alg.clustering UndirectedModularityMeasurer]
           [org.jgrapht.alg.connectivity BiconnectivityInspector ConnectivityInspector
            GabowStrongConnectivityInspector KosarajuStrongConnectivityInspector]
           [org.jgrapht.alg.flow DinicMFImpl EdmondsKarpMFImpl PushRelabelMFImpl]
           [org.jgrapht.alg.linkprediction AdamicAdarIndexLinkPrediction
            CommonNeighborsLinkPrediction HubDepressedIndexLinkPrediction
            HubPromotedIndexLinkPrediction JaccardCoefficientLinkPrediction
            LeichtHolmeNewmanIndexLinkPrediction LinkPredictionIndexNotWellDefinedException
            PreferentialAttachmentLinkPrediction ResourceAllocationIndexLinkPrediction
            SaltonIndexLinkPrediction SorensenIndexLinkPrediction]
           [org.jgrapht.alg.scoring ClusteringCoefficient Coreness PageRank]
           [org.jgrapht.alg.shortestpath DijkstraShortestPath]
           [org.jgrapht.traverse BreadthFirstIterator DepthFirstIterator]))

(defn- iter->set
  [^java.util.Iterator it]
  (loop [acc (transient #{})]
    (if (.hasNext it)
      (recur (conj! acc (.next it)))
      (persistent! acc))))

(defspec csr-traversal-and-dijkstra-match-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 2 18 40 (gen/choose 1 50)))]
    (let [c     (csr/from-graph gr)
          jg    (bridge/jaal->jgrapht gr)
          src   0
          dst   (dec (csr/order c))
          j-bfs (set (trav/bfs c src))
          j-dfs (set (trav/dfs c src))
          jg-bf (iter->set (BreadthFirstIterator. jg src))
          jg-df (iter->set (DepthFirstIterator. jg src))
          j-p   (pf/dijkstra c src dst)
          jg-sp (DijkstraShortestPath. jg)
          jg-p  (.getPath jg-sp src dst)
          j-ds  (pf/single-source-distances c src)
          jg-ss (.getPaths jg-sp src)]
      (and (= j-bfs jg-bf)
           (= j-dfs jg-df)
           (if (nil? jg-p)
             (nil? j-p)
             (and (some? j-p)
                  (bridge/approx= (:weight j-p) (.getWeight jg-p))))
           (every? (fn [v]
                     (let [d (.getWeight jg-ss v)]
                       (if (Double/isInfinite d)
                         (not (contains? j-ds v))
                         (and (contains? j-ds v)
                              (bridge/approx= (get j-ds v) d)))))
                   (csr/nodes c))))))

(defspec csr-connectivity-matches-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 1 18 38 (gen/return 1)))]
    (let [c      (csr/from-graph gr)
          jg     (bridge/jaal->jgrapht gr)
          jg-ci  (ConnectivityInspector. jg)
          j-wcc  (set (map set (conn/weakly-connected-components c)))
          jg-wcc (set (map set (.connectedSets jg-ci)))]
      (and (= j-wcc jg-wcc)
           (= (conn/connected? c) (.isConnected jg-ci))
           (if (csr/directed? c)
             (let [j-tar  (set (map set (conn/tarjan c)))
                   j-kos  (set (map set (conn/kosaraju c)))
                   jg-gab (set (map set (.stronglyConnectedSets (GabowStrongConnectivityInspector. jg))))
                   jg-kos (set (map set (.stronglyConnectedSets (KosarajuStrongConnectivityInspector. jg))))]
               (= j-tar j-kos jg-gab jg-kos))
             (let [{:keys [bridges articulation-points]} (conn/bridges-and-articulation-points c)
                   jg-bi  (BiconnectivityInspector. jg)
                   jg-brs (set (map (fn [e] #{(.getEdgeSource jg e) (.getEdgeTarget jg e)})
                                    (.getBridges jg-bi)))
                   jg-aps (set (.getCutpoints jg-bi))
                   jg-cor (Coreness. jg)
                   jg-cn  (into {} (.getScores jg-cor))
                   jg-deg (.getDegeneracy jg-cor)]
               (and (= (set (map set bridges)) jg-brs)
                    (= articulation-points jg-aps)
                    (= (conn/core-numbers c) jg-cn)
                    (= (conn/degeneracy c) jg-deg))))))))

(defspec csr-flow-and-min-cut-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 2 15 35 (gen/choose 1 30))]
    (let [c   (csr/from-graph gr)
          jg  (bridge/jaal->jgrapht gr)
          s   0
          t   (dec (csr/order c))
          jd  (:max-flow (flow/dinic c s t))
          je  (:max-flow (flow/edmonds-karp c s t))
          jp  (:max-flow (flow/push-relabel c s t))
          jgd (.getMaximumFlowValue (DinicMFImpl. jg) s t)
          jge (.getMaximumFlowValue (EdmondsKarpMFImpl. jg) s t)
          jgp (.getMaximumFlowValue (PushRelabelMFImpl. jg) s t)
          mc  (:cut-value (flow/s-t-min-cut c s t))]
      (and (bridge/approx= jd jgd)
           (bridge/approx= je jge)
           (bridge/approx= jp jgp)
           (bridge/approx= mc jgd)))))

(defspec csr-stoer-wagner-matches-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 2 14 30 (gen/choose 1 25))]
    (let [c   (csr/from-graph gr)
          jg  (bridge/jaal->jgrapht gr)
          jc  (:cut-value (flow/stoer-wagner c))
          jgc (.minCutWeight (StoerWagnerMinimumCut. jg))]
      (bridge/approx= jc jgc))))

(defspec csr-pagerank-triangles-and-modularity-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 2 15 35 (gen/return 1))]
    (let [c      (csr/from-graph gr)
          jg     (bridge/jaal->jgrapht gr)
          j-pr   (cent/pagerank c {:damping 0.85 :max-iterations 200 :tolerance 1e-10})
          jg-pr  (into {} (.getScores (PageRank. jg 0.85 200 1e-10)))
          jg-cc  (ClusteringCoefficient. jg)
          j-lcc  (into {} (for [u (csr/nodes c)] [u (comm/clustering-coefficient c u)]))
          jg-lcc (into {} (.getScores jg-cc))
          jg-tr  (.getGlobalClusteringCoefficient jg-cc)
          j-tr   (comm/transitivity c)
          j-tri  (comm/count-triangles c)
          jg-tri (GraphMetrics/getNumberOfTriangles jg)
          part   (comm/leiden c {:seed 42})
          j-mod  (comm/modularity c part)
          jg-mod (.modularity (UndirectedModularityMeasurer. jg)
                              (vec (vals (:communities part))))]
      (and (bridge/maps-approx= j-pr jg-pr 1e-4)
           (bridge/maps-approx= j-lcc jg-lcc 1e-6)
           (= j-tri jg-tri)
           (= (* 3 j-tri) (reduce + 0 (vals (comm/triangles-per-node c))))
           (bridge/approx= (comm/average-clustering-coefficient c)
                           (.getAverageClusteringCoefficient jg-cc) 1e-6)
           (if (Double/isNaN jg-tr)
             (bridge/approx= j-tr 0.0 1e-6)
             (bridge/approx= j-tr jg-tr 1e-6))
           (if (pos? (count (.edgeSet jg)))
             (bridge/approx= j-mod jg-mod 1e-5)
             true)))))

(defn- jgt-predict-safe
  [alg u v]
  (try
    (.predict alg u v)
    (catch LinkPredictionIndexNotWellDefinedException _
      ::undefined)))

(defspec link-prediction-all-indices-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 3 16 40 (gen/return 1))]
    (let [c      (csr/from-graph gr)
          jg     (bridge/jaal->jgrapht gr)
          ns     (vec (csr/nodes c))
          jg-cn  (CommonNeighborsLinkPrediction. jg)
          jg-jac (JaccardCoefficientLinkPrediction. jg)
          jg-aa  (AdamicAdarIndexLinkPrediction. jg)
          jg-ra  (ResourceAllocationIndexLinkPrediction. jg)
          jg-pa  (PreferentialAttachmentLinkPrediction. jg)
          jg-sal (SaltonIndexLinkPrediction. jg)
          jg-sor (SorensenIndexLinkPrediction. jg)
          jg-hpi (HubPromotedIndexLinkPrediction. jg)
          jg-hdi (HubDepressedIndexLinkPrediction. jg)
          jg-lhn (LeichtHolmeNewmanIndexLinkPrediction. jg)
          check  (fn [jaal-val jgt-val]
                   (if (= ::undefined jgt-val)
                     (bridge/approx= jaal-val 0.0 1e-9)
                     (bridge/approx= jaal-val jgt-val 1e-9)))]
      (every?
       (fn [u]
         (every?
          (fn [v]
            (if (= u v)
              true
              (let [dv (csr/out-degree c v)]
                (and (check (lp/common-neighbors c u v) (jgt-predict-safe jg-cn u v))
                     (check (lp/jaccard c u v) (jgt-predict-safe jg-jac u v))
                     (check (lp/adamic-adar c u v) (jgt-predict-safe jg-aa u v))
                     (check (lp/resource-allocation c u v) (jgt-predict-safe jg-ra u v))
                     (check (lp/preferential-attachment c u v) (jgt-predict-safe jg-pa u v))
                     (check (lp/salton c u v) (jgt-predict-safe jg-sal u v))
                     (check (lp/sorensen c u v) (jgt-predict-safe jg-sor u v))
                     (check (lp/hub-promoted c u v) (jgt-predict-safe jg-hpi u v))
                     (check (lp/hub-depressed c u v) (jgt-predict-safe jg-hdi u v))
                     ;; Note: JGraphT 1.5.3 has a precedence bug in LeichtHolmeNewmanIndexLinkPrediction
                     ;; computing `(cn / du) * dv` instead of `cn / (du * dv)`.
                     (let [jgt-lhn (jgt-predict-safe jg-lhn u v)]
                       (if (= ::undefined jgt-lhn)
                         (bridge/approx= (lp/leicht-holme-newman c u v) 0.0 1e-9)
                         (bridge/approx= (lp/leicht-holme-newman c u v)
                                         (/ jgt-lhn (double (* dv dv)))
                                         1e-9)))
                     (bridge/approx= (lp/adamic-adar gr u v) (lp/adamic-adar c u v) 1e-9)
                     (bridge/approx= (lp/jaccard gr u v) (lp/jaccard c u v) 1e-9)))))
          ns))
       ns))))

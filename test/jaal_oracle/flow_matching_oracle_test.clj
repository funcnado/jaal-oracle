(ns jaal-oracle.flow-matching-oracle-test
  "Differential oracle tests comparing `jaal.flow` and `jaal.matching` against
   JGraphT 1.5.3."
  (:require [clojure.set :as set]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.core :as jaal]
            [jaal.flow :as flow]
            [jaal.matching :as matching])
  (:import [java.util HashMap]
           [java.util.function Function]
           [org.jgrapht.alg StoerWagnerMinimumCut]
           [org.jgrapht.alg.flow DinicMFImpl EdmondsKarpMFImpl GusfieldGomoryHuCutTree
            PushRelabelMFImpl]
           [org.jgrapht.alg.flow.mincost CapacityScalingMinimumCostFlow
            MinimumCostFlowProblem$MinimumCostFlowProblemImpl]
           [org.jgrapht.alg.matching HopcroftKarpMaximumCardinalityBipartiteMatching
            KuhnMunkresMinimalWeightBipartitePerfectMatching
            SparseEdmondsMaximumCardinalityMatching]
           [org.jgrapht.graph DefaultDirectedWeightedGraph DefaultWeightedEdge SimpleWeightedGraph]))

(defspec max-flow-algorithms-match-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 2 14 35 (gen/choose 1 25)))]
    (let [jg    (bridge/jaal->jgrapht gr)
          s     0
          t     (dec (jaal/order gr))
          j-ek  (:max-flow (flow/edmonds-karp gr s t))
          j-din (:max-flow (flow/dinic gr s t))
          j-pr  (:max-flow (flow/push-relabel gr s t))
          jg-ek (.getMaximumFlowValue (EdmondsKarpMFImpl. jg) s t)
          jg-di (.getMaximumFlowValue (DinicMFImpl. jg) s t)
          jg-pr (.getMaximumFlowValue (PushRelabelMFImpl. jg) s t)]
      (and (bridge/approx= j-ek jg-ek)
           (bridge/approx= j-din jg-di)
           (bridge/approx= j-pr jg-pr)))))

(defspec s-t-min-cut-matches-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 2 14 35 (gen/choose 1 25)))]
    (let [jg    (bridge/jaal->jgrapht gr)
          s     0
          t     (dec (jaal/order gr))
          cut   (flow/s-t-min-cut gr s t)
          s-set (:source-side cut)
          t-set (:sink-side cut)
          jg-c  (.calculateMinCut (EdmondsKarpMFImpl. jg) s t)
          cap-sum (reduce + 0
                          (for [u s-set
                                [v w] (get-in gr [:out-edges u])
                                :when (contains? t-set v)]
                            w))]
      (and (contains? s-set s)
           (contains? t-set t)
           (empty? (set/intersection s-set t-set))
           (= (set/union s-set t-set) (set (keys (:nodes gr))))
           (bridge/approx= (:cut-value cut) jg-c)
           (bridge/approx= cap-sum jg-c)))))

(defspec stoer-wagner-global-min-cut-matches-jgrapht 60
  (prop/for-all [gr (g/gen-connected-undirected 2 14 25 (gen/choose 1 25))]
    (let [jg    (bridge/jaal->jgrapht gr)
          j-sw  (:cut-value (flow/stoer-wagner gr))
          jg-sw (.minCutWeight (StoerWagnerMinimumCut. jg))]
      (bridge/approx= j-sw jg-sw))))

(defspec gomory-hu-all-pairs-min-cut-matches-jgrapht 40
  (prop/for-all [gr (g/gen-connected-undirected 2 10 18 (gen/choose 1 20))]
    (let [jg    (bridge/jaal->jgrapht gr)
          j-gh  (flow/gomory-hu-tree gr)
          jg-gh (GusfieldGomoryHuCutTree. jg)
          ns    (vec (keys (:nodes gr)))]
      (every? (fn [u]
                (every? (fn [v]
                          (if (= u v)
                            true
                            (bridge/approx= (flow/min-cut-query j-gh u v)
                                            (.calculateMinCut jg-gh u v))))
                        ns))
              ns))))

(defn- solve-jgrapht-mcf
  [{:keys [nodes edges]}]
  (let [g    (DefaultDirectedWeightedGraph. DefaultWeightedEdge)
        caps (HashMap.)]
    (doseq [[u _] nodes] (.addVertex g u))
    (doseq [[u v cap cost] edges]
      (let [e (.addEdge g u v)]
        (.setEdgeWeight g e (double cost))
        (.put caps e (int cap))))
    (let [sup-fn (reify Function (apply [_ v] (int (- (get nodes v 0)))))
          low-fn (reify Function (apply [_ _] (int 0)))
          cap-fn (reify Function (apply [_ e] (.get caps e)))
          prob   (MinimumCostFlowProblem$MinimumCostFlowProblemImpl. g sup-fn cap-fn low-fn)
          alg    (CapacityScalingMinimumCostFlow.)]
      (try
        (Math/round (.getCost (.getMinimumCostFlow alg prob)))
        (catch IllegalArgumentException _ nil)))))

(defn- build-jaal-mcf
  [{:keys [nodes edges]}]
  (let [g0 (reduce-kv (fn [g u d] (jaal/add-node g u d)) (jaal/directed) nodes)]
    (reduce (fn [g [u v cap cost]]
              (jaal/add-edge g u v {:capacity cap :cost cost}))
            g0
            edges)))

(defspec min-cost-flow-nonneg-matches-jgrapht 80
  (prop/for-all [net (g/gen-balanced-flow-network 3 12 30 0 25 false)]
    (let [jg    (build-jaal-mcf net)
          j-ssp (:cost (flow/successive-shortest-path jg))
          j-nsx (:cost (flow/network-simplex jg))
          jg-c  (solve-jgrapht-mcf net)]
      (= j-ssp j-nsx jg-c))))

(defspec min-cost-flow-signed-dag-matches-jgrapht 80
  (prop/for-all [net (g/gen-balanced-flow-network 3 12 30 -15 20 true)]
    (let [jg    (build-jaal-mcf net)
          j-ssp (:cost (flow/successive-shortest-path jg))
          j-nsx (:cost (flow/network-simplex jg))
          jg-c  (solve-jgrapht-mcf net)]
      (= j-ssp j-nsx jg-c))))

(defspec network-simplex-cyclic-negative-costs-match-jgrapht 100
  ;; Includes negative-cost cycles, antiparallel arcs, and zero-demand circulations
  (prop/for-all [net (g/gen-balanced-flow-network 3 12 35 -20 20 false)]
    (let [jg    (build-jaal-mcf net)
          j-nsx (:cost (flow/network-simplex jg))
          jg-c  (solve-jgrapht-mcf net)]
      (= j-nsx jg-c))))

(defspec max-flow-float-and-zero-capacities-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 2 12 35
                                        (gen/fmap #(/ (double %) 4.0) (gen/choose 0 40)))]
    (let [jg    (bridge/jaal->jgrapht gr)
          s     0
          t     (dec (jaal/order gr))
          j-ek  (:max-flow (flow/edmonds-karp gr s t))
          j-din (:max-flow (flow/dinic gr s t))
          j-pr  (:max-flow (flow/push-relabel gr s t))
          jg-ek (.getMaximumFlowValue (EdmondsKarpMFImpl. jg) s t)
          jg-di (.getMaximumFlowValue (DinicMFImpl. jg) s t)
          jg-pr (.getMaximumFlowValue (PushRelabelMFImpl. jg) s t)]
      (and (bridge/approx= j-ek jg-ek 1e-4)
           (bridge/approx= j-din jg-di 1e-4)
           (bridge/approx= j-pr jg-pr 1e-4)))))

(defspec hopcroft-karp-matches-jgrapht 80
  (prop/for-all [{:keys [graph left right]} (g/gen-bipartite 1 10 25 (gen/return 1))]
    (let [jg    (bridge/jaal->jgrapht graph)
          j-hk  (:size (matching/hopcroft-karp graph))
          jg-hk (.size (.getEdges (.getMatching (HopcroftKarpMaximumCardinalityBipartiteMatching. jg left right))))]
      (= j-hk jg-hk))))

(defspec hungarian-assignment-matches-jgrapht 60
  (prop/for-all [[n rows] (gen/bind (gen/choose 1 8)
                                    (fn [n]
                                      (gen/tuple (gen/return n)
                                                 (gen/vector (gen/vector (gen/choose 0 50) n) n))))]
    (let [g-mat  (SimpleWeightedGraph. DefaultWeightedEdge)
          left   (set (for [i (range n)] [:l i]))
          right  (set (for [j (range n)] [:r j]))
          jaal-g (reduce (fn [g [i j]]
                           (jaal/add-edge g [:l i] [:r j] (nth (nth rows i) j)))
                         (reduce jaal/add-node (jaal/undirected) (concat left right))
                         (for [i (range n) j (range n)] [i j]))]
      (doseq [v (concat left right)] (.addVertex g-mat v))
      (doseq [i (range n) j (range n)]
        (let [e (.addEdge g-mat [:l i] [:r j])]
          (.setEdgeWeight g-mat e (double (nth (nth rows i) j)))))
      (let [j-res  (matching/hungarian jaal-g)
            jg-res (.getMatching (KuhnMunkresMinimalWeightBipartitePerfectMatching. g-mat left right))]
        (and (= (:size j-res) n)
             (bridge/approx= (:total-weight j-res) (.getWeight jg-res)))))))

(defspec blossom-general-matching-matches-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 16 35 (gen/return 1))]
    (let [jg    (bridge/jaal->jgrapht gr)
          j-bl  (:size (matching/blossom gr))
          jg-ed (.size (.getEdges (.getMatching (SparseEdmondsMaximumCardinalityMatching. jg))))]
      (= j-bl jg-ed))))

# jaal-oracle

Differential oracle test suite and performance benchmarks verifying [Jaal](https://github.com/funcnado/jaal) against [JGraphT 1.5.3](https://jgrapht.org/) via `test.check` property-based testing.

Keeping this suite in a dedicated companion repository keeps `jaal` **100% zero-dependency** while stress-testing its algorithms against an independent JVM reference implementation across thousands of generated graphs.

## Coverage

| Test Namespace | Algorithms Cross-Checked Against JGraphT 1.5.3 |
| :--- | :--- |
| `jaal-oracle.pathfinding-oracle-test` | Dijkstra, Bidirectional Dijkstra, Single-Source Distances, Unweighted BFS & Bidirectional BFS, A* (with admissible Euclidean heuristic), Bellman-Ford (+ negative cycle detection), Floyd-Warshall, Johnson, Yen's K-Shortest Paths, All Shortest Paths, All Simple Paths (`AllDirectedPaths`), Suurballe's Edge-Disjoint Paths, Binary-Lifting LCA, Chinese Postman |
| `jaal-oracle.connectivity-mst-oracle-test` | Connected/Weakly-Connected Components, Tarjan & Kosaraju SCCs (`Gabow`/`Kosaraju`), SCC Condensation (`getCondensation`), Bridges, Articulation Points, Biconnected Components & Block-Cut Tree (`BiconnectivityInspector`), K-Core, Core Numbers & Degeneracy (`Coreness`), Kruskal / Prim / Borůvka MST, Maximum Spanning Tree |
| `jaal-oracle.flow-matching-oracle-test` | Edmonds-Karp, Dinic, Push-Relabel, s-t Min-Cut (`MinimumSTCutAlgorithm`), Stoer-Wagner Global Min-Cut, Gomory-Hu All-Pairs Min-Cut (`GusfieldGomoryHuCutTree`), Min-Cost Flow (SSP & Network Simplex vs `CapacityScalingMinimumCostFlow`), Hopcroft-Karp, Hungarian Assignment, Edmonds' Blossom |
| `jaal-oracle.property-transform-oracle-test` | Bipartiteness, Directed Cyclicity, Eulerian Circuits (`HierholzerEulerianCycle`), Chordality, Maximal Cliques & Max Clique (`PivotBronKerbosch`), Exact / DSatur / Greedy Coloring (`BrownBacktrackColoring`, `SaturationDegreeColoring`), Planarity, Planar Embedding & Euler's Formula (Left-Right vs `BoyerMyrvoldPlanarityInspector`), VF2 Isomorphism, Transitive Closure & Reduction, Line Graphs |
| `jaal-oracle.analytics-oracle-test` | PageRank, Eigenvector, Katz, Closeness, Harmonic, Betweenness, Edge Betweenness, Diameter / Radius / Eccentricity (`GraphMeasurer`), Local & Global Clustering Coefficients, Transitivity, Triangle Counts (`GraphMetrics`), Modularity (`UndirectedModularityMeasurer`) |
| `jaal-oracle.dag-traversal-oracle-test` | DAG Lowest Common Ancestors (`NaiveLCAFinder`), DAG Path Counting (`DagAllPathsCounter`), DAG Shortest Path & Semiring Reliability, DAG Transitive Closure & Reduction, Topological Sort (`TopologicalOrderIterator`), BFS & DFS Reachability |
| `jaal-oracle.csr-oracle-test` | `jaal.csr/CSRGraph` fast paths & `jaal.link-prediction`: BFS, DFS, Dijkstra, SSSP, Connected Components, Tarjan & Kosaraju SCCs, Bridges & Articulation Points, K-Core / Coreness, Dinic / Edmonds-Karp / Push-Relabel, s-t Min-Cut, Stoer-Wagner, PageRank, Triangles, Clustering Coefficients, Transitivity, Modularity, and all 10 JGraphT Link Prediction indices |

## Usage

By default, `deps.edn` pulls the latest pinned commit of `io.github.funcnado/jaal` directly from GitHub so anyone can clone and run the suite anywhere:

```bash
# Run the full JGraphT differential oracle test suite
clojure -M:test

# Run head-to-head Jaal vs JGraphT benchmarks (optionally filter by substring)
clojure -M:bench
clojure -M:bench dinic pagerank simplex

# Format & lint
clojure -M:format check
clojure -M:lint
```

### Testing Against a Local `../jaal` Checkout

Use the `:local` alias to override the Git dependency with `../jaal`:

```bash
clojure -M:local:test
clojure -M:local:bench
```

## License

Copyright © 2026 funcnado. Distributed under the [MIT License](LICENSE).

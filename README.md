# jaal-oracle

Differential oracle test suite and performance benchmarks verifying [Jaal](https://github.com/funcnado/jaal) against [JGraphT 1.5.3](https://jgrapht.org/) via `test.check` property-based testing.

Keeping this suite in a dedicated companion repository keeps `jaal` **100% zero-dependency** while stress-testing its algorithms against an independent JVM reference implementation across thousands of generated graphs.

## Coverage

| Test Namespace | Algorithms Cross-Checked Against JGraphT 1.5.3 |
| :--- | :--- |
| `jaal-oracle.pathfinding-oracle-test` | Dijkstra, Bidirectional Dijkstra, Single-Source Distances, Bellman-Ford (+ negative cycle detection), Floyd-Warshall, Johnson, Yen's K-Shortest Paths, Suurballe's Edge-Disjoint Paths, Binary-Lifting LCA, Chinese Postman |
| `jaal-oracle.connectivity-mst-oracle-test` | Connected/Weakly-Connected Components, Tarjan & Kosaraju SCCs (`Gabow`/`Kosaraju`), Bridges & Articulation Points (`BiconnectivityInspector`), K-Core & Degeneracy (`Coreness`), Kruskal / Prim / Borůvka MST |
| `jaal-oracle.flow-matching-oracle-test` | Edmonds-Karp, Dinic, Push-Relabel, Stoer-Wagner Global Min-Cut, Gomory-Hu All-Pairs Min-Cut (`GusfieldGomoryHuCutTree`), Min-Cost Flow (SSP & Network Simplex vs `CapacityScalingMinimumCostFlow`), Hopcroft-Karp, Hungarian Assignment, Edmonds' Blossom |
| `jaal-oracle.property-transform-oracle-test` | Bipartiteness, Directed Cyclicity, Eulerian Circuits, Chordality, Maximal Cliques (`PivotBronKerbosch`), Exact Chromatic Number (`BrownBacktrackColoring`), Planarity (Left-Right vs `BoyerMyrvoldPlanarityInspector`), VF2 Isomorphism, Transitive Closure & Reduction, Line Graphs |
| `jaal-oracle.analytics-oracle-test` | PageRank, Closeness, Harmonic, Betweenness, Edge Betweenness, Diameter / Radius / Eccentricity (`GraphMeasurer`), Local & Global Clustering Coefficients, Transitivity, Modularity (`UndirectedModularityMeasurer`) |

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

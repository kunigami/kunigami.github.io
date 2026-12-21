---
source: blog/_posts/2026-08-17-euclidean-mst.md
git_blob: de916163d74dbfb393223f75311abd3355150d5c
keywords: ["Euclidean minimum spanning tree", "Borůvka", "Kruskal", "KD-tree", "union-find", "Delaunay triangulation", "matroids", "SciPy", "Codex"]
principles: ["Each group can select its cheapest external link independently before the groups merge.", "Reducing theoretical work can lose to a simpler implementation when the extra machinery is costly."]
---

# Euclidean Minimum Spanning Tree

Borůvka's algorithm joins each component to its nearest neighbor. KD-trees help avoid enumerating all pairwise distances, and Delaunay triangulation offers another shortcut in two dimensions. Benchmarks on three-dimensional points show how implementation choices can outweigh theoretical savings.

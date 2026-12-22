---
source: blog/_posts/2026-12-13-mst-profiling.md
git_blob: 327df4d2a36ebe00bf27891116d0f75ce02d01c2
schema_version: 2
keywords: ["PGO", "maximum spanning tree", "control-flow graph", "flow conservation", "critical edges", "Kruskal", "LLVM", "profiling overhead", "ChatGPT"]
principles: ["Use conservation constraints to infer some measurements from others. Choose the most expensive independent set of measurements that can safely be omitted."]
mechanisms: ["Count edges outside a maximum spanning tree and infer the remaining counts from flow balance."]
methodology: ["Model instrumentation cost on a graph and compare possible sets of counters by the cost of measurements they avoid."]
analogies: ["Execution counts through a block satisfy a conservation rule like flow through a network node."]
trade_offs: []
themes: []
personal_reflections: ["A familiar topic from optimization classes and contests resurfaced in compiler profiling."]
related_works: ["Profile-Guided Optimization", "Executing Instructions", "An Introduction to Matroids", "Dijkstra And The Longest Path", "Learning in the age of AI", "Euclidean Minimum Spanning Tree", "Network Matrices", "The Hungarian Algorithm"]
---

# PGO Profiling and Maximum Spanning Trees

Flow conservation lets LLVM infer some control-flow edge counts from others. A maximum spanning tree selects the most expensive edges to leave uninstrumented, reducing profiling overhead. Writing out the reasoning exposed questions that ChatGPT had left unexplored.

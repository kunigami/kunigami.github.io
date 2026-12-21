---
source: blog/_posts/2026-12-13-mst-profiling.md
git_blob: 327df4d2a36ebe00bf27891116d0f75ce02d01c2
keywords: ["PGO", "maximum spanning tree", "control-flow graph", "flow conservation", "critical edges", "Kruskal", "LLVM", "profiling overhead", "ChatGPT"]
principles: ["Use conservation constraints to infer some measurements from others. Choose the most expensive independent set of measurements that can safely be omitted."]
---

# PGO Profiling and Maximum Spanning Trees

Flow conservation lets LLVM infer some control-flow edge counts from others. A maximum spanning tree selects the most expensive edges to leave uninstrumented, reducing profiling overhead. Writing out the reasoning exposed questions that ChatGPT had left unexplored.

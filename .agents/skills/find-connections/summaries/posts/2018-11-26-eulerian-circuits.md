---
source: blog/_posts/2018-11-26-eulerian-circuits.md
git_blob: bc53aa4213e6d0d162ac93a43ae6f86215d93c4e
schema_version: 2
keywords: ["Eulerian circuits", "Königsberg bridges", "degree parity", "directed graphs", "undirected graphs", "cycle splicing", "graph traversal"]
principles: ["Balanced arrivals and departures let small closed walks be spliced into one larger tour.", "Finding a valid route and counting all such routes can differ sharply in difficulty."]
mechanisms: ["Build a closed walk from unused edges and splice additional closed walks at shared vertices."]
methodology: ["Separate the existence, construction and counting questions for directed and undirected graphs."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Eulerian Circuits

The bridges of Königsberg motivate asking whether one closed walk can use every edge exactly once. Degree conditions and joining smaller tours yield a construction. Counting tours turns out to differ substantially between directed and undirected graphs.

---
source: blog/_posts/2022-12-02-hungarian.md
git_blob: 23a41bd82b0bf3659400fe2b340099cf466f4488
schema_version: 2
keywords: ["Hungarian algorithm", "assignment problem", "weighted bipartite matching", "linear programming duality", "augmenting paths", "tight edges", "vertex potentials", "Python"]
principles: ["Adjust prices until additional choices become eligible, then reroute existing assignments to make room for one more.", "When a candidate solution meets an independent bound, the two certify optimality."]
mechanisms: ["An alternating path rearranges earlier assignments while changes in dual variables expose new eligible edges."]
methodology: ["Derive the assignment algorithm through a linear program and its dual and check equality of their costs."]
analogies: ["The next edge made available by a price change reminded the blogger of Kruskal's greedy choice."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Tree Ring Matching using the KMP Algorithm", "An Introduction to Matroids", "Lagrangean Relaxation - Theory", "Totally Unimodular Matrices"]
---

# The Hungarian Algorithm

The Hungarian algorithm solves weighted bipartite assignment by maintaining a matching and prices on vertices. Adjusting prices exposes new edges for augmenting paths. Linear programming duality explains why a complete matching on tight edges is optimal.

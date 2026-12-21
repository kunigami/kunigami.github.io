---
source: blog/_posts/2022-12-02-hungarian.md
git_blob: 23a41bd82b0bf3659400fe2b340099cf466f4488
keywords: ["Hungarian algorithm", "assignment problem", "weighted bipartite matching", "linear programming duality", "augmenting paths", "tight edges", "vertex potentials", "Python"]
principles: ["Adjust prices until additional choices become eligible, then reroute existing assignments to make room for one more.", "When a candidate solution meets an independent bound, the two certify optimality."]
---

# The Hungarian Algorithm

The Hungarian algorithm solves weighted bipartite assignment by maintaining a matching and prices on vertices. Adjusting prices exposes new edges for augmenting paths. Linear programming duality explains why a complete matching on tight edges is optimal.

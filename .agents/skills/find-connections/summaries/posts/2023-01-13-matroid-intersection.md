---
source: blog/_posts/2023-01-13-matroid-intersection.md
git_blob: 3de711880afaab9493660bcdbc9b341e10c5af02
schema_version: 2
keywords: ["matroid intersection", "exchange graph", "augmenting sequences", "circuits", "independent sets", "bipartite matching", "Lawler", "Krogdahl"]
principles: ["When no single addition is legal, a sequence of substitutions can free capacity under two independent constraints and yield a larger feasible set."]
mechanisms: ["A directed graph of possible substitutions exposes a sequence that increases the common independent set."]
methodology: []
analogies: ["Exchanges in a pair of matroids generalize alternating paths in graph matching."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Partition Matroids", "The Hungarian Algorithm", "Python Type Hints"]
---

# Matroid Intersection

Finding a largest set independent in two matroids requires exchanges that preserve both constraints. Paths in an auxiliary graph describe how to remove and add elements for a net gain. Bipartite matching illustrates the general augmentation algorithm.

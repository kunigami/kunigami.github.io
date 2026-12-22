---
source: blog/_posts/2012-09-16-flood-it!-an-exact-approach.md
git_blob: 70f989c4471450a980124e2a288451f529d42db4
schema_version: 2
keywords: ["Flood-It", "integer linear programming", "NP-hardness", "greedy algorithms", "approximation", "connected components", "lower bounds"]
principles: ["A move with a small immediate gain can open access to a much larger region on a later turn."]
mechanisms: []
methodology: ["Compare greedy moves, repeated color cycles and an exact integer model on game boards."]
analogies: []
trade_offs: ["Exact search pays for a guarantee that a quick heuristic cannot give."]
themes: []
personal_reflections: ["Even cycling through all colors gives a provable approximation."]
related_works: []
---

# Flood it! An exact approach

Minimizing moves in Flood-It means choosing colors that absorb adjacent regions and unlock future moves. The post compares greedy choices, bounds and approximation algorithms with an integer programming formulation that can certify optimal solutions.

---
source: blog/_posts/2013-08-13-totally-unimodular-matrix-recognition.md
git_blob: 54c60fd9a1ffedc74a00b811a610c748fcba5d10
schema_version: 2
keywords: ["Seymour decomposition", "total unimodularity", "network matrices", "matroid intersection", "Schrijver", "polynomial time"]
principles: ["A global property becomes testable when an object splits into recognizable pieces and the allowed ways of joining them preserve that property."]
mechanisms: ["Split a matrix into smaller pieces joined by permitted sums and test the basic components."]
methodology: ["Use Seymour's characterization to turn a structural theorem into a recognition procedure."]
analogies: []
trade_offs: ["An efficient theoretical criterion can still require a complex implementation."]
themes: []
personal_reflections: []
related_works: ["Totally Unimodular Matrices", "Network Matrices"]
---

# Totally Unimodular Matrix Recognition

Seymour's decomposition theorem reduces recognition of totally unimodular matrices to smaller components, including network matrices and a few exceptional cases. Finding a valid decomposition connects the recognition algorithm to matroid intersection.

---
source: blog/_posts/2021-08-17-max-non-empty-intersection.md
git_blob: 742343e82cb985469a6f4b0a644079b2cedc2ec5
schema_version: 2
keywords: ["linear inequalities", "maximum feasible subsystem", "least relaxed linear program", "subsequences", "dynamic programming", "NP-completeness"]
principles: ["Sorting thresholds in one dimension turns simultaneous feasibility into choosing where to split an ordered list. Multiple dimensions remove that simple ordering."]
mechanisms: []
methodology: ["Order the constraints by their thresholds to search for a feasible subset, then examine how the argument changes in higher dimensions."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The blogger wonders how effective a fractional relaxation would be in practice."]
related_works: ["Lagrangean Relaxation - Theory"]
---

# Maximum Non-Empty Intersection of Constraints

Sorting one-variable inequalities by threshold turns the largest jointly satisfiable subset into a problem about ordering zeros and ones. A simple scan finds the best split. Allowing multiple variables leads to a much harder problem related to integer programming.

---
source: blog/_posts/2012-02-05-lagrangean-relaxation-theory.md
git_blob: 53aa8cbbb1b1dec95ca22259bf060bfea4d5d1dd
schema_version: 2
keywords: ["Lagrangian relaxation", "integer programming", "facility location", "Lagrangian multipliers", "dual bounds", "penalty method"]
principles: ["Replacing difficult constraints with prices for violating them can separate coupled decisions while preserving a bound on the original optimum."]
mechanisms: ["A multiplier turns a constraint violation into a term of the objective."]
methodology: ["Choose constraints to remove by inspecting the subproblems that remain in a facility-location model."]
analogies: []
trade_offs: ["A simpler subproblem may give a weaker bound."]
themes: []
personal_reflections: []
related_works: []
---

# Lagrangean Relaxation - Theory

Lagrangian relaxation moves selected constraints into an integer program's objective as penalties. Choosing which rules to relax makes facility location easier to solve while preserving a bound on the cost of a feasible solution.

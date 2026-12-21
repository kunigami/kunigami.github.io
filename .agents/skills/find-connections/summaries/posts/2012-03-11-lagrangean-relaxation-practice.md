---
source: blog/_posts/2012-03-11-lagrangean-relaxation-practice.md
git_blob: d6e3d1398866892e7aa8f8a73317d1520ad1dcc9
keywords: ["subgradient method", "Lagrangean relaxation", "facility location", "Beasley", "upper bound", "lower bound", "C++"]
principles: ["Use violations to adjust the price of each relaxed constraint.", "The gap between a feasible answer and a bound measures how much improvement is still possible."]
---

# Lagrangean Relaxation - Practice

A subgradient method adjusts Lagrangian multipliers according to constraint violations. For uncapacitated facility location, assigning customers to the cheapest open facility supplies a feasible solution. Experiments compare the resulting upper and lower bounds.

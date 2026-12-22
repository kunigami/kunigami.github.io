---
source: blog/_posts/2022-04-16-euclidean-algorithm-in-lean.md
git_blob: e77d6138ac9a09f247d5137f9e84b47d84844240
schema_version: 2
keywords: ["Lean", "Euclidean algorithm", "greatest common divisor", "divisibility", "truncated subtraction", "termination", "Curry–Howard correspondence"]
principles: ["A recursive proof needs two distinct arguments. Each step must preserve the answer and decrease a quantity that cannot decrease forever."]
mechanisms: ["Repeated division reduces the arguments while preserving their common divisors."]
methodology: ["Work backward from the proof goal to identify missing arithmetic lemmas."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The formal proof required reversing the usual direction of some arguments."]
related_works: ["Peano's Axioms in Lean"]
---

# The Euclidean Algorithm in Lean

Formalizing Euclid's algorithm in Lean requires proving that taking a remainder preserves common divisors and makes the recursive argument smaller. Even familiar operations such as subtraction need careful definitions when values are restricted to natural numbers.

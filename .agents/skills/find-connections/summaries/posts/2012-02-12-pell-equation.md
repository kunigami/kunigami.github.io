---
source: blog/_posts/2012-02-12-pell-equation.md
git_blob: 19370b288b218b6bdb304b769e7ab22871222483
schema_version: 2
keywords: ["Pell equation", "Diophantine equations", "continued fractions", "Bézout's identity", "Pythagorean triples", "fundamental solution", "Haskell"]
principles: ["Once a smallest solution is known, a composition rule that preserves the defining equation generates further solutions."]
mechanisms: []
methodology: ["Connect rational approximations and continued fractions to a search for integer solutions, then implement the construction in Haskell."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["Conversions between integral and floating-point types required explicit handling."]
related_works: []
---

# Pell Equation

Continued fractions yield a fundamental integer solution to Pell's equation. Repeated composition generates more solutions from that seed. A Haskell implementation follows examples of Diophantine equations including Pythagorean triples and Bézout's identity.

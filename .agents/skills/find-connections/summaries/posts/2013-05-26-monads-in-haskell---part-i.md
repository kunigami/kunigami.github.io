---
source: blog/_posts/2013-05-26-monads-in-haskell---part-i.md
git_blob: 98d11f99df9de5b6d97e3c18b862b56e3244dd03
schema_version: 2
keywords: ["Haskell", "Maybe monad", "list monad", "bind", "do notation", "associativity", "monad laws"]
principles: ["The same sequence of operations can stop on a missing value or branch over many values by changing how steps are joined."]
mechanisms: []
methodology: ["Compare chaining with explicit binds and do notation and check the monad laws."]
analogies: ["An optional value is like a box that can be empty. A list can hold several alternatives."]
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Monads in Haskell - Part I

Haskell's bind operator and do notation chain computations while the monad determines how results propagate. Maybe stops a chain on failure, while the list monad follows multiple possible results.

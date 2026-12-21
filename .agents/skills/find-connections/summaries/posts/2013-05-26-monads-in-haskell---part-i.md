---
source: blog/_posts/2013-05-26-monads-in-haskell---part-i.md
git_blob: 98d11f99df9de5b6d97e3c18b862b56e3244dd03
keywords: ["Haskell", "Maybe monad", "list monad", "bind", "do notation", "associativity", "monad laws"]
principles: ["The same sequence of operations can stop on a missing value or branch over many values by changing how steps are joined."]
---

# Monads in Haskell - Part I

Haskell's bind operator and do notation chain computations while the monad determines how results propagate. Maybe stops a chain on failure, while the list monad follows multiple possible results.

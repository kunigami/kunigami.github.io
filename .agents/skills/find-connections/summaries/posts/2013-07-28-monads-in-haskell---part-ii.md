---
source: blog/_posts/2013-07-28-monads-in-haskell---part-ii.md
git_blob: 0755aeb9521fa6141305d13a55c5bc6099415b1f
keywords: ["Haskell", "Writer monad", "State monad", "Reader monad", "monoids", "mappend", "logging"]
principles: ["A common rule for combining logs or threading state lets each computation describe just its own contribution."]
---

# Monads in Haskell - Part II

Writer accumulates a log alongside a computation using a monoid to combine entries. State passes an updated value from one step to the next. Both move repetitive bookkeeping out of individual Haskell functions.

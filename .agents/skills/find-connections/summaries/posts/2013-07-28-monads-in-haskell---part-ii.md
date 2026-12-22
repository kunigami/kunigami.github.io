---
source: blog/_posts/2013-07-28-monads-in-haskell---part-ii.md
git_blob: 0755aeb9521fa6141305d13a55c5bc6099415b1f
schema_version: 2
keywords: ["Haskell", "Writer monad", "State monad", "Reader monad", "monoids", "mappend", "logging"]
principles: ["A common rule for combining logs or threading state lets each computation describe just its own contribution."]
mechanisms: ["A reader shares one context while a state computation passes its changed context to the next step."]
methodology: ["Compare computations that append a log, update state or consult an environment."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Monads in Haskell - Part II

Writer accumulates a log alongside a computation using a monoid to combine entries. State passes an updated value from one step to the next. Both move repetitive bookkeeping out of individual Haskell functions.

---
source: blog/_posts/2014-07-19-monad-transformers.md
git_blob: 44cb879372ef9e074926ada3322657a041bb88f1
schema_version: 2
keywords: ["monad transformers", "MaybeT", "ListT", "StateT", "MonadTrans", "lift", "Haskell"]
principles: ["Layering independent rules for state, failure and alternatives makes it possible to use their effects together in one computation."]
mechanisms: ["A lift embeds an action in a surrounding layer while preserving access to the original computation."]
methodology: ["Build stacks from optional values, lists and state to see how their effects interact."]
analogies: ["Wrapping one kind of computation inside another gives the layers of an onion."]
trade_offs: []
themes: []
personal_reflections: ["A difficult chapter of Real World Haskell led to a separate explanation."]
related_works: ["Real World Haskell", "Monads in Haskell - Part I", "Monads in Haskell - Part II"]
---

# Monad Transformers

Monad transformers combine effects such as failure, multiple alternatives and mutable state in Haskell. MaybeT, ListT and StateT wrap another monad so that computations can use several effects within one stack.

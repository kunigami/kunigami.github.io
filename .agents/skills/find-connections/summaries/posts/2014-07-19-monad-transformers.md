---
source: blog/_posts/2014-07-19-monad-transformers.md
git_blob: 44cb879372ef9e074926ada3322657a041bb88f1
keywords: ["monad transformers", "MaybeT", "ListT", "StateT", "MonadTrans", "lift", "Haskell"]
principles: ["Layering independent rules for state, failure and alternatives makes it possible to use their effects together in one computation."]
---

# Monad Transformers

Monad transformers combine effects such as failure, multiple alternatives and mutable state in Haskell. MaybeT, ListT and StateT wrap another monad so that computations can use several effects within one stack.

---
source: blog/_posts/2011-12-04-haskell-typeclasses.md
git_blob: 5405ba95043591ccf4f07f137d97d63cfb878603
keywords: ["Haskell", "typeclasses", "Eq", "Show", "deriving", "newtype", "parametric types"]
principles: ["A collection can inherit an operation from its elements when a rule explains how to combine their individual results."]
---

# Haskell – Typeclasses

Typeclasses specify operations such as equality while letting each Haskell type supply its implementation. Deriving instances avoids boilerplate. Equality for a list depends on the same capability being available for its elements.

---
source: blog/_posts/2011-11-06-haskell-function-currying.md
git_blob: 3ea47f27fc2424d75a33705015a0e2178bff5970
schema_version: 2
keywords: ["Haskell", "currying", "partial application", "Haskell Curry", "argument order", "C++", "bind2nd"]
principles: ["Fixing some inputs turns a general operation into a reusable specialized one. Argument order determines which specializations are convenient."]
mechanisms: ["Applying the first argument returns a function waiting for the next argument."]
methodology: ["Change the argument order to investigate how to specialize a function on its second parameter."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Haskell – Function Currying

A multiargument Haskell function can take one argument and return a more specialized function. Reordering parameters makes it possible to fix a later argument first. C++ binders offer a parallel way to reuse existing functions.

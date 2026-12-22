---
source: blog/_posts/2012-08-05-combinators-in-haskell.md
git_blob: 679c349792324c77ad8c33be684aca0aa77473b8
schema_version: 2
keywords: ["combinatory logic", "Haskell", "lambda calculus", "identity", "Kestrel", "Starling", "Y combinator", "fixed point"]
principles: ["Factoring out recurring patterns of argument passing lets functions be assembled without naming their inputs."]
mechanisms: []
methodology: ["Translate named functions into combinations of a few rules for routing arguments."]
analogies: ["Bird names give memorable identities to recurring ways of passing arguments."]
trade_offs: []
themes: ["Point-free composition"]
personal_reflections: []
related_works: []
---

# Combinators in Haskell

Combinators encode recurring patterns of function application without naming the arguments being manipulated. Haskell examples range from identity and constant functions to rearranging arguments and obtaining recursion through a fixed point.

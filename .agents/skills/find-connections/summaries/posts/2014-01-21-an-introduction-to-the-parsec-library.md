---
source: blog/_posts/2014-01-21-an-introduction-to-the-parsec-library.md
git_blob: e951ede4721be0908f80f7a15cf768e28ea8ef83
schema_version: 2
keywords: ["Parsec", "parser combinators", "expression parsing", "applicative functors", "monads", "lexer", "Haskell"]
principles: ["A fixed sequence of parsing steps can be specified in advance. When the next step depends on the last result, the parser needs a way to choose it dynamically.", "The shape of a computation can be known before its inputs only when earlier results do not select later steps."]
mechanisms: []
methodology: ["Build parsers from small combinators and compare applicative composition with monadic sequencing."]
analogies: ["Treating a parser as a wrapper is less intuitive than wrapping a value in a container."]
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# An Introduction to the Parsec Library

Parsec builds an expression parser by combining small Haskell parsers for individual tokens and grammatical patterns. Applicative composition describes a fixed structure, while monadic composition can use earlier results to choose what to parse next.

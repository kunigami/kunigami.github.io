---
source: blog/_posts/2016-06-27-exploring-ocaml.md
git_blob: 67a6758e2438280eea0843ee281e9e38f27589da
schema_version: 2
keywords: ["OCaml", "Okasaki", "Real World OCaml", "labeled arguments", "optional parameters", "option type", "type inference"]
principles: ["Representing an omitted argument explicitly lets a function distinguish a missing value from every valid input."]
mechanisms: ["Labels select arguments by name and defaults fill omitted optional arguments."]
methodology: []
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The blogger learned OCaml to follow Okasaki's implementations."]
related_works: ["Purely Functional Data Structures"]
---

# Exploring OCaml

Learning OCaml to follow Okasaki's data structure examples starts with expressions, types and function definitions. Labeled and optional arguments make call sites more expressive, with option values distinguishing an omitted argument from a supplied one.

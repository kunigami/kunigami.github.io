---
source: blog/_posts/2017-12-16-generalized-tries-in-ocaml.md
git_blob: f9bc27678e91c5db98b5abfe6a28c6e1c975b93e
schema_version: 2
keywords: ["generalized tries", "OCaml", "tree keys", "product types", "sum types", "nested maps", "Okasaki"]
principles: ["Let the structure of a key determine the structure of the lookup. Alternatives select branches and successive fields select nested entries."]
mechanisms: []
methodology: ["Derive a lookup structure from products, alternatives and recursive parts in the key type."]
analogies: []
trade_offs: []
themes: ["Structural decomposition"]
personal_reflections: ["The blogger found the nested type relationships difficult to reason about."]
related_works: ["Largest sets of subsequences in OCaml", "Polymorphic Recursion in OCaml"]
---

# Generalized Tries in OCaml

A trie can implement a map whose keys have internal structure. Splitting alternatives into separate branches and handling pairs with nested maps generalizes string tries to keys built from sums, products and recursive types.

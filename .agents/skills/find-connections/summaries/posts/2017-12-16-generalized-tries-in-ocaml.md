---
source: blog/_posts/2017-12-16-generalized-tries-in-ocaml.md
git_blob: f9bc27678e91c5db98b5abfe6a28c6e1c975b93e
keywords: ["generalized tries", "OCaml", "tree keys", "product types", "sum types", "nested maps", "Okasaki"]
principles: ["Let the structure of a key determine the structure of the lookup. Alternatives select branches and successive fields select nested entries."]
---

# Generalized Tries in OCaml

A trie can implement a map whose keys have internal structure. Splitting alternatives into separate branches and handling pairs with nested maps generalizes string tries to keys built from sums, products and recursive types.

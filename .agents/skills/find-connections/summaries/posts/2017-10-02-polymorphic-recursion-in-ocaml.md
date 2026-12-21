---
source: blog/_posts/2017-10-02-polymorphic-recursion-in-ocaml.md
git_blob: 3306aac61b7f8341a96ce8dc625596c874701367
keywords: ["polymorphic recursion", "non-uniform recursive types", "OCaml", "binary random access lists", "structural decomposition", "Okasaki"]
principles: ["Grouping pairs at every level makes the same operation recur on a new type of element, so the operation must be generic across levels."]
---

# Polymorphic Recursion in OCaml

Pairing elements at successive levels of a binary random access list changes the element type at each recursive step. OCaml needs explicit polymorphism for a function that calls itself on these progressively nested pairs.

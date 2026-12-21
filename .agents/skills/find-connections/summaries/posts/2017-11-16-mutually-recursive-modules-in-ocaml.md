---
source: blog/_posts/2017-11-16-mutually-recursive-modules-in-ocaml.md
git_blob: c435ef173f31d2a76f9d4ddca23b91bc884276ef
keywords: ["recursive modules", "OCaml", "bootstrapping", "heap merging", "recursive signatures", "Okasaki"]
principles: ["A structure can use a smaller instance of itself to group pending work if both sides expose enough information to resolve the circular definition."]
---

# Mutually Recursive Modules in OCaml

Data structure bootstrapping constructs a heap containing other heaps to make merging cheaper. The circular dependency between the outer structure and its internal implementation motivates mutually recursive OCaml modules and signatures.

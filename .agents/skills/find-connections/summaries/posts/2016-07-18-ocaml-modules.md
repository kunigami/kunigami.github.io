---
source: blog/_posts/2016-07-18-ocaml-modules.md
git_blob: 6119c12c8ed79292ff0272b18eded74ebc44ed6c
keywords: ["OCaml", "modules", "signatures", "functors", "destructive substitution", "abstract types", "type sharing", "Comparable"]
principles: ["Specifying only the operations required of a component lets the same construction work with many implementations."]
---

# OCaml Modules

OCaml module signatures hide implementation choices. Functors take a module providing operations such as comparison and generate a specialized implementation. Type sharing and destructive substitution let multiple interfaces refer to the same underlying type.

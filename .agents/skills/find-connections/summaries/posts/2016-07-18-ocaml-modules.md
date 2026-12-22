---
source: blog/_posts/2016-07-18-ocaml-modules.md
git_blob: 6119c12c8ed79292ff0272b18eded74ebc44ed6c
schema_version: 2
keywords: ["OCaml", "modules", "signatures", "functors", "destructive substitution", "abstract types", "type sharing", "Comparable"]
principles: ["Specifying only the operations required of a component lets the same construction work with many implementations."]
mechanisms: ["A functor accepts a module with required operations and produces a specialized module."]
methodology: []
analogies: []
trade_offs: ["A narrow signature preserves implementation freedom but limits which relationships between types a caller can use."]
themes: []
personal_reflections: []
related_works: ["Exploring OCaml"]
---

# OCaml Modules

OCaml module signatures hide implementation choices. Functors take a module providing operations such as comparison and generate a specialized implementation. Type sharing and destructive substitution let multiple interfaces refer to the same underlying type.

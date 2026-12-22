---
source: blog/_posts/2018-06-24-writing-javascript-using-ocaml.md
git_blob: 44ecb8b27d558d91a2071a8652b214b8a2bb2f0d
schema_version: 2
keywords: ["BuckleScript", "ReasonML", "OCaml", "js_of_ocaml", "TypeScript", "JavaScript interoperability", "static typing"]
principles: ["Compiling into an established language can retain access to its ecosystem while shifting some errors to an earlier stage."]
mechanisms: []
methodology: ["Compare generated JavaScript with handwritten idioms and examine how well wrappers preserve structure."]
analogies: []
trade_offs: ["Static checking before compilation comes with the cost of adapting library interfaces."]
themes: []
personal_reflections: []
related_works: ["Persistent Data Structures"]
---

# Writing JavaScript using OCaml

BuckleScript compiles OCaml or ReasonML to JavaScript. Examples weigh the benefits of static checking and functional abstractions against the effort of integrating with existing JavaScript libraries and tools.

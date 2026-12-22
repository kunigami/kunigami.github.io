---
source: blog/_posts/2014-05-18-javascript-prototyping.md
git_blob: 88bd15fcc9869dec0862a89c2f5c40eab5913ea8
schema_version: 2
keywords: ["JavaScript", "prototype chain", "Object.prototype", "property lookup", "constructors", "this", "ES6 classes"]
principles: ["Delegating a missing property to a shared ancestor lets many objects reuse behavior while retaining local overrides."]
mechanisms: ["A local property shadows an inherited one while missing properties continue up the chain."]
methodology: ["Compare object literals, constructors and class syntax by inspecting their shared prototypes."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Javascript Prototyping

JavaScript objects delegate property lookup through a chain of prototypes. Strings, arrays and functions share behavior through common ancestors. Constructor functions and ES6 classes expose different ways to organize that inheritance.

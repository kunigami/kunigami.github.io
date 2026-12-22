---
source: blog/_posts/2022-03-01-moving-semantics-cpp.md
git_blob: b4baea96e5d6e2531da00be22fe6d0bea75a2d04
schema_version: 2
keywords: ["C++", "move semantics", "rvalue references", "lvalues", "overload resolution", "std::move", "constructor elision"]
principles: ["When the original value can be consumed, transfer responsibility for its resources instead of duplicating their contents.", "Permission to consume a value does not by itself transfer anything."]
mechanisms: ["An rvalue reference enables an operation that takes over resources if the type implements it."]
methodology: ["Compare overload selection for named values, temporaries and references to them."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Rust Memory Management"]
---

# Move Semantics in C++

C++ move semantics let a new object take over resources from a value that can be consumed. Value categories and overload resolution determine when this happens. Reference binding and constructor elision complicate counting actual moves and copies.

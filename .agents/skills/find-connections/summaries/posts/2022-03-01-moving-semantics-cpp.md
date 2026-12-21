---
source: blog/_posts/2022-03-01-moving-semantics-cpp.md
git_blob: b4baea96e5d6e2531da00be22fe6d0bea75a2d04
keywords: ["C++", "move semantics", "rvalue references", "lvalues", "overload resolution", "std::move", "constructor elision"]
principles: ["When the original value can be consumed, transfer responsibility for its resources instead of duplicating their contents."]
---

# Move Semantics in C++

C++ move semantics let a new object take over resources from a value that can be consumed. Value categories and overload resolution determine when this happens. Reference binding and constructor elision complicate counting actual moves and copies.

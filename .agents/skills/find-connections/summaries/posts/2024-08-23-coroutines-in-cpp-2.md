---
source: blog/_posts/2024-08-23-coroutines-in-cpp-2.md
git_blob: 7a8470657b5f6ec0577137599b692b73cd922d79
schema_version: 2
keywords: ["C++ coroutines", "symmetric transfer", "continuations", "final suspension", "co_await", "await_suspend", "coroutine handle"]
principles: ["Passing control straight to the next waiting computation avoids growing the call stack at every handoff."]
mechanisms: ["Returning a handle transfers execution directly to the next coroutine instead of starting another nested resumption."]
methodology: ["Trace nested waits and returns in a minimal library to see where the call stack grows."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Coroutines in C++ - The API"]
---

# Coroutines in C++: A Minimal Library

A small C++ coroutine library explores what happens when one coroutine awaits another repeatedly. Recording a continuation and using symmetric transfer lets a finishing coroutine return control to its caller without building a long chain of nested resume calls.

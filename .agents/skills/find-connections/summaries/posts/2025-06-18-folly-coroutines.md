---
source: blog/_posts/2025-06-18-folly-coroutines.md
git_blob: d5d1a3734c1a4be5f3442f32e2d6d3c000dfa1c2
schema_version: 2
keywords: ["Folly coroutines", "co_await", "Task", "SemiFuture", "executors", "callback hell", "lifetimes", "parallelism"]
principles: ["Expressing dependencies as sequential steps simplifies control flow, but any data needed after a pause must remain available until execution resumes."]
mechanisms: []
methodology: ["Rewrite dependent callbacks as sequential waits and trace exceptions and execution across suspension points."]
analogies: ["Combining synchronous and asynchronous code poses a similar interface problem in Python and C++."]
trade_offs: ["Sequential syntax simplifies reading but can hide lifetime and scheduling requirements."]
themes: []
personal_reflections: []
related_works: ["Folly Futures", "Folly Executors", "Coroutines in C++ - The API"]
---

# Folly Coroutines

Folly coroutines express chains of asynchronous operations in sequential syntax. Examples connect SemiFutures to executors, explore which objects must survive suspension and show how to run operations concurrently or bridge to synchronous code.

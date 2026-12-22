---
source: blog/_posts/2015-07-19-javascript-promises.md
git_blob: 1c42691a69ec5ffd3cbd6f372c463f0d6650aa81
schema_version: 2
keywords: ["JavaScript", "ES6", "Promises/A+", "then", "callbacks", "asynchronous execution", "rejection"]
principles: ["Representing a future outcome explicitly lets callers attach later steps before it is ready and pass failures along the same chain."]
mechanisms: ["A handler can return another promise so the next handler waits for its outcome."]
methodology: []
analogies: []
trade_offs: []
themes: ["Sequencing asynchronous actions", "Error propagation"]
personal_reflections: []
related_works: []
---

# JavaScript Promises

A promise represents the eventual success or failure of an asynchronous operation. Chaining then calls passes results to later work, including operations that return promises themselves, and lets failures propagate to a shared handler.

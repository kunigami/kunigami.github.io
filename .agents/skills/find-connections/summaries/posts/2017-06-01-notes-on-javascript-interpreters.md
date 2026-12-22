---
source: blog/_posts/2017-06-01-notes-on-javascript-interpreters.md
git_blob: 63144acceff19b939debd4c7fa78229f55b4fff4
schema_version: 2
keywords: ["JavaScript", "event loop", "run to completion", "Web Workers", "V8", "garbage collection", "machine code generation"]
principles: ["When each job runs to completion, one long job postpones everything waiting behind it even if the other jobs are ready."]
mechanisms: ["A queued task waits for the current JavaScript job to finish. Long computations delay unrelated callbacks."]
methodology: []
analogies: ["V8 sharing structure between objects recalls persistent data structures."]
trade_offs: ["Workers keep the main event loop responsive but require explicit communication."]
themes: []
personal_reflections: []
related_works: ["Notes on how browsers work", "Web Workers", "Persistent Data Structures", "Notes on Javascript Memory Profiling in Google Chrome"]
---

# Notes on JavaScript Interpreters

JavaScript's event loop lets a job run to completion before another starts. This ordering explains how long computations delay callbacks and why workers help. The post connects the language's execution model with V8's implementation.

---
source: blog/_posts/2017-06-01-notes-on-javascript-interpreters.md
git_blob: 63144acceff19b939debd4c7fa78229f55b4fff4
keywords: ["JavaScript", "event loop", "run to completion", "Web Workers", "V8", "garbage collection", "machine code generation"]
principles: ["When each job runs to completion, one long job postpones everything waiting behind it even if the other jobs are ready."]
---

# Notes on JavaScript Interpreters

JavaScript's event loop lets a job run to completion before another starts. This ordering explains how long computations delay callbacks and why workers help. The post connects the language's execution model with V8's implementation.

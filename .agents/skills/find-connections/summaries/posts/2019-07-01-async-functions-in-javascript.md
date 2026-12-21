---
source: blog/_posts/2019-07-01-async-functions-in-javascript.md
git_blob: 1e57dde9e8146847059b168dbcf50df48d77991c
keywords: ["JavaScript", "ES2017", "async await", "promises", "generators", "iterators", "error handling"]
principles: ["A suspended computation can resume at its saved position when an eventual result arrives, letting asynchronous steps be written in order."]
---

# Async Functions in JavaScript

JavaScript async functions express a chain of promises in sequential code. Reimplementing the behavior with a generator and an iterator shows how awaiting a result suspends execution and how fulfillment resumes it.

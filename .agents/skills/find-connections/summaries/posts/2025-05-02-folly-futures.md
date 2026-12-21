---
source: blog/_posts/2025-05-02-folly-futures.md
git_blob: 903766bc2175feadc8be88cb5c6bfe7601f7a844
keywords: ["Folly futures", "SemiFuture", "continuations", "executors", "exception handling", "C++", "asynchronous execution"]
principles: ["Leaving the execution policy undecided until a result is consumed lets the caller choose where subsequent work runs."]
---

# Folly Futures

Folly futures support chaining work after asynchronous completion and passing failures along the chain. A SemiFuture leaves execution policy open until an executor is attached, giving the consumer control over where continuations run.

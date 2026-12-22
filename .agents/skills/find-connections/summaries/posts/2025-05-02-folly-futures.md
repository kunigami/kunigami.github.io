---
source: blog/_posts/2025-05-02-folly-futures.md
git_blob: 903766bc2175feadc8be88cb5c6bfe7601f7a844
schema_version: 2
keywords: ["Folly futures", "SemiFuture", "continuations", "executors", "exception handling", "C++", "asynchronous execution"]
principles: ["Leaving the execution policy undecided until a result is consumed lets the caller choose where subsequent work runs.", "Mapping a new system onto a familiar one reduces what must be learned from scratch and creates additional cues for recall."]
mechanisms: ["A continuation describes work that can begin once a result becomes available."]
methodology: ["Compare standard and Folly futures by checking readiness, handling failures and chaining dependent operations."]
analogies: ["The blogger uses std::async as a point of comparison for the executor that determines where work runs."]
trade_offs: []
themes: ["Teaching by comparison", "Splitting a topic into independent posts"]
personal_reflections: ["Learning Folly through differences from familiar C++ futures reduced mental effort and built associations for recall. A long section on executors became a separate post."]
related_works: ["Futures in C++", "Move Semantics in C++", "On Memory", "Shared Libraries"]
---

# Folly Futures

Folly futures support chaining work after asynchronous completion and passing failures along the chain. A SemiFuture leaves execution policy open until an executor is attached, giving the consumer control over where continuations run.

---
source: blog/_posts/2015-11-27-software-transactional-memory-in-haskell.md
git_blob: d47894b6c958126c5a5e0f41609521e7958fe9da
schema_version: 2
keywords: ["software transactional memory", "STM", "Haskell", "TVar", "MVar", "deadlock", "rollback", "orElse"]
principles: ["Grouping related changes into one transaction lets callers combine operations without agreeing on a global order for acquiring locks."]
mechanisms: ["A transaction groups reads and writes to shared variables so other threads observe one committed change."]
methodology: []
analogies: ["A full or empty synchronization cell can be modeled by a transaction that waits for a condition."]
trade_offs: []
themes: ["Atomicity and composability"]
personal_reflections: []
related_works: ["Haskell Concurrent Programming"]
---

# Software transactional memory in Haskell

Two transfers taking locks in opposite orders can deadlock. Haskell's software transactional memory groups reads and writes to TVars into a single atomic operation, allowing smaller updates to be composed into a larger transaction.

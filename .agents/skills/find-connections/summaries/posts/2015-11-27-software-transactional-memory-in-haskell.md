---
source: blog/_posts/2015-11-27-software-transactional-memory-in-haskell.md
git_blob: d47894b6c958126c5a5e0f41609521e7958fe9da
keywords: ["software transactional memory", "STM", "Haskell", "TVar", "MVar", "deadlock", "rollback", "orElse"]
principles: ["Grouping related changes into one transaction lets callers combine operations without agreeing on a global order for acquiring locks."]
---

# Software transactional memory in Haskell

Two transfers taking locks in opposite orders can deadlock. Haskell's software transactional memory groups reads and writes to TVars into a single atomic operation, allowing smaller updates to be composed into a larger transaction.

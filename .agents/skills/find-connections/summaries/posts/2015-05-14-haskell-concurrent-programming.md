---
source: blog/_posts/2015-05-14-haskell-concurrent-programming.md
git_blob: e7104548960c4551703473c18e92c54bc2636740
keywords: ["Haskell", "MVar", "Chan", "weak head normal form", "par", "seq", "evaluation strategies", "parallelism"]
principles: ["Scheduling a deferred computation in parallel helps only if the worker evaluates enough of the result before another worker needs it."]
---

# Haskell Concurrent Programming

Haskell threads coordinate through single-slot MVars and queued channels. Lazy evaluation complicates parallelism because evaluating an outer constructor may leave most work undone. Evaluation strategies separate decisions about when to force results from the computation itself.

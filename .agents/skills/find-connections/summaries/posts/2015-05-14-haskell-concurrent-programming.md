---
source: blog/_posts/2015-05-14-haskell-concurrent-programming.md
git_blob: e7104548960c4551703473c18e92c54bc2636740
schema_version: 2
keywords: ["Haskell", "MVar", "Chan", "weak head normal form", "par", "seq", "evaluation strategies", "parallelism"]
principles: ["Scheduling a deferred computation in parallel helps only if the worker evaluates enough of the result before another worker needs it."]
mechanisms: ["An empty synchronized cell blocks a reader while a full one blocks the next writer."]
methodology: ["Contrast coordinating independent threads with evaluating pure expressions in parallel."]
analogies: []
trade_offs: ["Creating work for another processor has overhead even if the result is never forced."]
themes: []
personal_reflections: []
related_works: []
---

# Haskell Concurrent Programming

Haskell threads coordinate through single-slot MVars and queued channels. Lazy evaluation complicates parallelism because evaluating an outer constructor may leave most work undone. Evaluation strategies separate decisions about when to force results from the computation itself.

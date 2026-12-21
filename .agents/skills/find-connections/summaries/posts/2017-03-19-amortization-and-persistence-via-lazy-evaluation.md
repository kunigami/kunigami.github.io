---
source: blog/_posts/2017-03-19-amortization-and-persistence-via-lazy-evaluation.md
git_blob: 3010466c7d67b0c39f5b781ed57382d50685fa03
keywords: ["persistence", "lazy evaluation", "memoization", "stream queue", "execution DAG", "suspended lists", "amortized analysis", "Okasaki"]
principles: ["When histories branch, several futures may try to spend the same past savings. Sharing the deferred result prevents repeated payment."]
---

# Amortization and Persistence via Lazy Evaluation

Branching from an old version of a persistent queue can repeat expensive work and break an ordinary amortized bound. Sharing memoized suspensions across a graph of versions lets multiple operations benefit from a computation paid for once.

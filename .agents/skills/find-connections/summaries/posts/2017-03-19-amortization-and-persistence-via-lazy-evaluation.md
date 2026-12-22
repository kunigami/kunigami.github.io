---
source: blog/_posts/2017-03-19-amortization-and-persistence-via-lazy-evaluation.md
git_blob: 3010466c7d67b0c39f5b781ed57382d50685fa03
schema_version: 2
keywords: ["persistence", "lazy evaluation", "memoization", "stream queue", "execution DAG", "suspended lists", "amortized analysis", "Okasaki"]
principles: ["When histories branch, several futures may try to spend the same past savings. Sharing the deferred result prevents repeated payment.", "A cost argument for a linear history may fail if several descendants can claim the same savings."]
mechanisms: ["Memoization allows branches of a persistent history to share the result of a forced suspension."]
methodology: []
analogies: ["Unevaluated operations are debts that must be paid before their results are needed."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Amortization Analysis", "Streams and Lazy Evaluation in OCaml", "Persistent Data Structures"]
---

# Amortization and Persistence via Lazy Evaluation

Branching from an old version of a persistent queue can repeat expensive work and break an ordinary amortized bound. Sharing memoized suspensions across a graph of versions lets multiple operations benefit from a computation paid for once.

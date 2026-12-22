---
source: blog/_posts/2017-07-09-eliminating-amortization.md
git_blob: 653aeb2bbdcbe719309d2c58baf5e9e37654109c
schema_version: 2
keywords: ["real-time queues", "scheduled binomial heaps", "lazy evaluation", "rotation", "worst-case bounds", "Okasaki", "OCaml"]
principles: ["Start expensive maintenance before its deadline and advance it a little on each ordinary operation to bound the longest delay."]
mechanisms: []
methodology: ["Convert the accounting used in an amortized proof into a schedule for performing actual steps."]
analogies: ["A scheduled queue rotation is like paying down debt in installments before it comes due."]
trade_offs: ["Bounding each delay requires splitting a monolithic operation and keeping track of unfinished work."]
themes: []
personal_reflections: ["Multiple queue implementations motivated a shared set of tests."]
related_works: ["Purely Functional Data Structures", "Persistent Data Structures"]
---

# Eliminating Amortization

A good average cost can hide an occasional slow operation. Okasaki's real-time queues and scheduled binomial heaps spread a rotation or chain of carries over earlier operations so that the needed results are ready on time.

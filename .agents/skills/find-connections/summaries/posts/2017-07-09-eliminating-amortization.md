---
source: blog/_posts/2017-07-09-eliminating-amortization.md
git_blob: 653aeb2bbdcbe719309d2c58baf5e9e37654109c
keywords: ["real-time queues", "scheduled binomial heaps", "lazy evaluation", "rotation", "worst-case bounds", "Okasaki", "OCaml"]
principles: ["Start expensive maintenance before its deadline and advance it a little on each ordinary operation to bound the longest delay."]
---

# Eliminating Amortization

A good average cost can hide an occasional slow operation. Okasaki's real-time queues and scheduled binomial heaps spread a rotation or chain of carries over earlier operations so that the needed results are ready on time.

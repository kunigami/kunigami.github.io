---
source: blog/_posts/2022-05-18-flumejava.md
git_blob: 614ff7147e844d3c40cf005d60eebaaab0a75d9d
keywords: ["FlumeJava", "MapReduce", "deferred evaluation", "ParallelDo fusion", "sink flattening", "shuffle", "pipeline optimization"]
principles: ["Delaying execution until the full plan is visible lets adjacent operations share a pass and avoid writing intermediate results."]
---

# [Paper] FlumeJava

FlumeJava records operations on distributed collections before executing them. Seeing the whole pipeline lets an optimizer fuse adjacent work and remove intermediate stages. Experiments compare generated MapReduce jobs with naive and hand-tuned pipelines.

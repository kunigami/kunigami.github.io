---
source: blog/_posts/2022-05-18-flumejava.md
git_blob: 614ff7147e844d3c40cf005d60eebaaab0a75d9d
schema_version: 2
keywords: ["FlumeJava", "MapReduce", "deferred evaluation", "ParallelDo fusion", "sink flattening", "shuffle", "pipeline optimization"]
principles: ["Delaying execution until the full plan is visible lets adjacent operations share a pass and avoid writing intermediate results."]
mechanisms: ["Represent a computation as a graph, fuse compatible operations and materialize intermediate results only where necessary."]
methodology: []
analogies: ["FlumeJava plays the role of a high-level language over MapReduce as a lower-level execution model."]
trade_offs: ["Deferred evaluation creates opportunities for global optimization but separates a program's written order from its execution."]
themes: []
personal_reflections: []
related_works: []
---

# [Paper] FlumeJava

FlumeJava records operations on distributed collections before executing them. Seeing the whole pipeline lets an optimizer fuse adjacent work and remove intermediate stages. Experiments compare generated MapReduce jobs with naive and hand-tuned pipelines.

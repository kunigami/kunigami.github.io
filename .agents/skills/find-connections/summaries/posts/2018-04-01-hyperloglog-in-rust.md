---
source: blog/_posts/2018-04-01-hyperloglog-in-rust.md
git_blob: c23d65991b001b6f3dfad8bb092efe34a7340cd1
schema_version: 2
keywords: ["HyperLogLog", "Rust", "cardinality estimation", "leading zeros", "harmonic mean", "stochastic averaging", "range corrections"]
principles: ["The rarest event observed hints at how many chances there were to see it. Combining estimates from many groups reduces the effect of luck."]
mechanisms: ["A register records the most extreme run observed in each group and the group results are combined."]
methodology: ["Vary the number of groups and compare the estimates against known distinct counts."]
analogies: []
trade_offs: ["More groups reduce estimation error while consuming more memory."]
themes: []
personal_reflections: []
related_works: []
---

# HyperLogLog in Rust

HyperLogLog estimates distinct counts without storing every item. Rare patterns of leading bits in hashed values indicate how large a set is likely to be. Combining many small registers reduces variability. Rust experiments examine estimation error.

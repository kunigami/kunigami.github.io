---
source: blog/_posts/2018-04-01-hyperloglog-in-rust.md
git_blob: c23d65991b001b6f3dfad8bb092efe34a7340cd1
keywords: ["HyperLogLog", "Rust", "cardinality estimation", "leading zeros", "harmonic mean", "stochastic averaging", "range corrections"]
principles: ["The rarest event observed hints at how many chances there were to see it. Combining estimates from many groups reduces the effect of luck."]
---

# HyperLogLog in Rust

HyperLogLog estimates distinct counts without storing every item. Rare patterns of leading bits in hashed values indicate how large a set is likely to be. Combining many small registers reduces variability. Rust experiments examine estimation error.

---
source: blog/_posts/2015-01-29-bloom-filters.md
git_blob: 328b6e1b10662a77d891d9244a09b83c11659f41
keywords: ["Bloom filter", "probabilistic data structures", "false positives", "bit array", "MurmurHash", "hash functions", "Bloomier filters"]
principles: ["Share storage among many items when a possible match can be checked elsewhere and a definite miss avoids that check."]
---

# Bloom Filters

A Bloom filter represents a set by marking several shared bit positions per item. Collisions can make absent items look present, but a clear bit rules out membership. Python experiments explore how space and hash choices affect false positives.

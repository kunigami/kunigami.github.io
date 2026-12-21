---
source: blog/_posts/2024-06-22-negative-bloom-filter.md
git_blob: f2a8dca3d9026b8248621ede56b3c63485a6a7df
keywords: ["negative cache", "Bloom filters", "false positives", "false negatives", "hash collisions", "remote key-value store", "eviction"]
principles: ["Choose which errors to tolerate by their consequences. Forgetting a cached absence costs a lookup, while inventing an absence can hide a valid result."]
---

# Negative Bloom Filters

A cache of missing keys can forget a miss and incur another remote lookup, but falsely claiming a key is missing gives a wrong answer. These reversed Bloom filter requirements motivate a bounded hash table that replaces entries on collision.

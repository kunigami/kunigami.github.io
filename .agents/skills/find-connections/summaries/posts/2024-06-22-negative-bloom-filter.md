---
source: blog/_posts/2024-06-22-negative-bloom-filter.md
git_blob: f2a8dca3d9026b8248621ede56b3c63485a6a7df
schema_version: 2
keywords: ["negative cache", "Bloom filters", "false positives", "false negatives", "hash collisions", "remote key-value store", "eviction"]
principles: ["Choose which errors to tolerate by their consequences. Forgetting a cached absence costs a lookup, while inventing an absence can hide a valid result."]
mechanisms: ["Replacing a colliding entry may forget a real absence while checking the stored key prevents inventing one."]
methodology: ["Reverse the usual membership error requirements and start with caches of zero and one element."]
analogies: []
trade_offs: ["A forgotten miss repeats a lookup. An incorrect negative can suppress a valid record."]
themes: []
personal_reflections: []
related_works: ["Bloom Filters"]
---

# Negative Bloom Filters

A cache of missing keys can forget a miss and incur another remote lookup, but falsely claiming a key is missing gives a wrong answer. These reversed Bloom filter requirements motivate a bounded hash table that replaces entries on collision.

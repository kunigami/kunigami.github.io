---
source: blog/_posts/2018-07-20-log-structured-merge-trees.md
git_blob: 9fe94ae9ad9568c873263ac2ff6b0615b42defb0
schema_version: 2
keywords: ["LSM tree", "memtable", "B+ tree", "append log", "tiered compaction", "leveled compaction", "write amplification"]
principles: ["Collect small changes in batches to avoid expensive individual updates. Merging batches later limits how many places a reader must check."]
mechanisms: ["Flush sorted runs and merge them between levels. Filters help skip runs that cannot contain a key."]
methodology: []
analogies: ["Compaction distributes deferred maintenance across writes in the same way amortized analysis spreads an occasional costly operation."]
trade_offs: ["Reducing random writes can increase read and rewrite costs."]
themes: []
personal_reflections: []
related_works: ["Eliminating Amortization", "Bloom Filters"]
---

# Log Structured Merge Trees

Log-structured merge trees buffer writes and flush sorted runs to disk. Compaction combines runs in the background, trading repeated rewriting for fewer places to search. Recently updated values can often be found before consulting larger levels.

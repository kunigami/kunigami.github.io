---
source: blog/_posts/2018-07-20-log-structured-merge-trees.md
git_blob: 9fe94ae9ad9568c873263ac2ff6b0615b42defb0
keywords: ["LSM tree", "memtable", "B+ tree", "append log", "tiered compaction", "leveled compaction", "write amplification"]
principles: ["Collect small changes in batches to avoid expensive individual updates. Merging batches later limits how many places a reader must check."]
---

# Log Structured Merge Trees

Log-structured merge trees buffer writes and flush sorted runs to disk. Compaction combines runs in the background, trading repeated rewriting for fewer places to search. Recently updated values can often be found before consulting larger levels.

---
source: blog/_posts/2016-03-13-tree-ring-matching-using-the-kmp-algorithm.md
git_blob: 62af2b8bd658fe27c428650f3d6edbce0bcab1e6
keywords: ["dendrochronology", "Biosphere 2", "KMP", "Knuth–Morris–Pratt", "prefix-suffix overlap", "tree rings", "fossils"]
principles: ["Align the end of one partial record with the beginning of another to recover a history longer than either record alone.", "A failed match still reveals which shorter matches remain possible."]
---

# Tree Ring Matching using the KMP Algorithm

A Biosphere 2 exhibit inspires a string matching problem. Overlapping growth rings from living and fossil trees extend a chronology into the past. Knuth–Morris–Pratt finds the longest suffix of one record matching a prefix of another.

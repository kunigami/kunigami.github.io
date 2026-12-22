---
source: blog/_posts/2016-03-13-tree-ring-matching-using-the-kmp-algorithm.md
git_blob: 62af2b8bd658fe27c428650f3d6edbce0bcab1e6
schema_version: 2
keywords: ["dendrochronology", "Biosphere 2", "KMP", "Knuth–Morris–Pratt", "prefix-suffix overlap", "tree rings", "fossils"]
principles: ["Align the end of one partial record with the beginning of another to recover a history longer than either record alone.", "A failed match still reveals which shorter matches remain possible."]
mechanisms: ["A prefix table tells the search how much of the previous match it can retain."]
methodology: ["Turn a museum demonstration into a sequence problem, implement a simple baseline and compare it with a string search algorithm."]
analogies: ["The outer rings of an older tree and inner rings of a younger tree play the roles of a suffix and a prefix."]
trade_offs: ["A quadratic comparison may suffice for a few thousand rings despite its worse scaling."]
themes: []
personal_reflections: ["An exhibit at Biosphere 2 prompted the blogger to revisit KMP."]
related_works: []
---

# Tree Ring Matching using the KMP Algorithm

A Biosphere 2 exhibit inspires a string matching problem. Overlapping growth rings from living and fossil trees extend a chronology into the past. Knuth–Morris–Pratt finds the longest suffix of one record matching a prefix of another.

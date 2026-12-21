---
source: blog/_posts/2019-11-09-aho-corasick.md
git_blob: 3374f230f282f2162b41357b07df57609c5d9669
keywords: ["Aho–Corasick", "trie", "failure links", "output links", "multiple pattern matching", "KMP", "Python"]
principles: ["When a partial match fails, retain the longest ending that could begin another match and continue without rereading the input."]
---

# Aho-Corasick

Aho–Corasick searches for many strings in one pass. A trie shares common beginnings, and failure links preserve the longest useful suffix after a mismatch. Output links let a Python implementation report overlapping matches.

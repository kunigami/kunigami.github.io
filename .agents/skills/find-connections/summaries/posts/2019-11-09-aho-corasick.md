---
source: blog/_posts/2019-11-09-aho-corasick.md
git_blob: 3374f230f282f2162b41357b07df57609c5d9669
schema_version: 2
keywords: ["Aho–Corasick", "trie", "failure links", "output links", "multiple pattern matching", "KMP", "Python"]
principles: ["When a partial match fails, retain the longest ending that could begin another match and continue without rereading the input."]
mechanisms: ["A failed transition follows a suffix link while retaining the current input position."]
methodology: []
analogies: ["Failure edges generalize the prefix fallback of single-pattern string matching to a trie of many patterns."]
trade_offs: []
themes: []
personal_reflections: ["Self-referential nodes complicated the first Rust implementation."]
related_works: ["Tree Ring Matching using the KMP Algorithm"]
---

# Aho-Corasick

Aho–Corasick searches for many strings in one pass. A trie shares common beginnings, and failure links preserve the longest useful suffix after a mismatch. Output links let a Python implementation report overlapping matches.

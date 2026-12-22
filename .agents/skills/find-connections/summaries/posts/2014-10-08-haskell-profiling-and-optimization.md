---
source: blog/_posts/2014-10-08-haskell-profiling-and-optimization.md
git_blob: f246d5056ac672825b80116161564464e04740c8
schema_version: 2
keywords: ["GHC", "profiling", "heap allocation", "ByteString", "Core", "SPOJ", "Haskell", "input parsing"]
principles: ["Measuring where time and memory go can reveal that reading the input costs more than the arithmetic the program was written to perform.", "Reducing repeated input conversions may matter more than speeding up the core calculation."]
mechanisms: []
methodology: ["Compare time and allocation reports with a graphical profile before changing the program."]
analogies: []
trade_offs: ["Simpler interfaces can hide allocation overhead."]
themes: []
personal_reflections: []
related_works: []
---

# Haskell Profiling and Optimization

Summing batches of numbers exceeded a programming contest time limit. GHC time and allocation profiles, heap graphs and compiler Core help investigate where a simple Haskell program spends its resources, including the cost of String versus ByteString input.

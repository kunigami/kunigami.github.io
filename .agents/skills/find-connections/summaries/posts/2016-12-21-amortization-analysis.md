---
source: blog/_posts/2016-12-21-amortization-analysis.md
git_blob: eaa34126670e1a71daa036ee76741dc07c872b2f
keywords: ["amortized analysis", "potential function", "physicist's method", "banker's method", "splay trees", "two-list queue", "Okasaki"]
principles: ["Account for accumulated work in the state of a structure so many cheap steps can pay for an occasional expensive one."]
---

# Amortization Analysis

A queue made from two lists occasionally needs an expensive reversal. The physicist's potential method accounts for that work across many cheap operations. Splay trees illustrate how structural changes can similarly pay for future searches.

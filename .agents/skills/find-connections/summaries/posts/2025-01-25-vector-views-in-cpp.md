---
source: blog/_posts/2025-01-25-vector-views-in-cpp.md
git_blob: 64e4b1bf890e90302810019392d9647782f120da
schema_version: 2
keywords: ["C++", "std::vector", "std::span", "reference_wrapper", "indirection", "noncontiguous views", "reserve", "iterator invalidation"]
principles: ["A view saves copying by referring to original storage, so its validity depends on what can move or disappear underneath it."]
mechanisms: []
methodology: ["Compare references, wrappers, pointers, indices and spans as ways of selecting elements without copying."]
analogies: []
trade_offs: ["A lightweight view saves storage but can outlive its source or be invalidated when elements move."]
themes: []
personal_reflections: []
related_works: []
---

# Vector Views in C++

Grouping people by age without copying records motivates a C++ vector view. A span works for contiguous slices, while an index list can represent scattered rows in their original order. Comparing pointers and reference wrappers also highlights the cost of vector reallocation.

---
source: blog/_posts/2017-09-01-numerical-representations-as-inspiration-for-data-structures.md
git_blob: 9814295343d8eebcc8de8242fd68b6bf30bfd39c
schema_version: 2
keywords: ["binary random access lists", "skew binary numbers", "binomial heaps", "carry propagation", "Okasaki", "numeral systems"]
principles: ["When block sizes correspond to digit weights, adding an item resembles incrementing a counter. A different number system can limit the chain of merges.", "Changing how a quantity is represented can remove a long chain of dependent operations."]
mechanisms: ["Allowing a digit of two under a placement constraint bounds carry propagation in skew binary."]
methodology: ["Use numeral systems to design data structures, then change the representation to improve a worst-case bound."]
analogies: ["Adding a digit with a carry corresponds to inserting a tree and merging equal-sized trees."]
trade_offs: ["A less intuitive representation gives more predictable insertion times."]
themes: []
personal_reflections: []
related_works: ["Purely Functional Data Structures"]
---

# Numerical Representations as inspiration for Data Structures

Binary digits can indicate which sizes of complete trees appear in a random access list or binomial heap. Adding an element resembles incrementing a counter. Changing the numeral representation changes how far a carry can propagate.

---
source: blog/_posts/2021-01-09-max-area-under-histogram.md
git_blob: cb7fa549cba87d0af8a3e4bad1ed465081b236f3
schema_version: 2
keywords: ["histogram", "largest rectangle", "monotonic stack", "binary matrix", "nearest smaller element", "amortized analysis"]
principles: ["Keep unresolved candidates until a single observation settles several at once. If each candidate enters and leaves once, total work stays linear.", "A higher-dimensional search can reduce to repeated solutions of a simpler problem."]
mechanisms: ["When the next bar is shorter, close rectangles that can no longer extend to the right."]
methodology: ["Compare exhaustive enumeration with an ordered stack, then reuse the histogram solution on rows of a binary matrix."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Max Area Under a Histogram

A monotone stack keeps histogram bars whose right boundaries are still unknown. A shorter bar settles several rectangles at once, so each bar enters and leaves only once. Treating rows as successive histograms extends the method to binary matrices.

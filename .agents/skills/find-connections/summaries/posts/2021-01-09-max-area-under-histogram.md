---
source: blog/_posts/2021-01-09-max-area-under-histogram.md
git_blob: cb7fa549cba87d0af8a3e4bad1ed465081b236f3
keywords: ["histogram", "largest rectangle", "monotonic stack", "binary matrix", "nearest smaller element", "amortized analysis"]
principles: ["Keep unresolved candidates until a single observation settles several at once. If each candidate enters and leaves once, total work stays linear."]
---

# Max Area Under a Histogram

A monotone stack keeps histogram bars whose right boundaries are still unknown. A shorter bar settles several rectangles at once, so each bar enters and leaves only once. Treating rows as successive histograms extends the method to binary matrices.

---
source: blog/_posts/2020-07-31-buddy-memory-allocation.md
git_blob: 59eab81d5eac9ea1a8d6429553483381a80641d5
keywords: ["buddy allocator", "memory fragmentation", "powers of two", "block splitting", "coalescing", "free lists", "Python"]
principles: ["Restricting sizes makes a matching neighbor easy to find and merge, but rounding requests up leaves some space unused."]
---

# Buddy Memory Allocation

A buddy allocator rounds memory requests to powers of two and splits larger blocks as needed. A freed block can merge with its matching neighbor when both are available. Simple address arithmetic and size classes come at the cost of unused space.

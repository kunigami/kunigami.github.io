---
source: blog/_posts/2026-09-11-memory-reclaim.md
git_blob: fa39b3a8bc235f5840d36141e83d5eb45722fb8a
keywords: ["Linux", "memory reclamation", "MGLRU", "kswapd", "watermarks", "backpressure", "cgroups", "swap", "zswap", "page faults"]
principles: ["Start recovering space at a threshold before the supply runs out.", "Moving or compressing less active data saves memory at the price of extra work when that data is needed again."]
---

# Linux Memory Reclamation

Linux reclaims physical memory as free pages fall below watermarks. Page tables, folios and multigenerational LRU help account for and select candidates. Swap and zswap trade disk activity or compression work for space, with cgroups imposing additional limits.

---
source: blog/_posts/2026-09-11-memory-reclaim.md
git_blob: fa39b3a8bc235f5840d36141e83d5eb45722fb8a
schema_version: 2
keywords: ["Linux", "memory reclamation", "MGLRU", "kswapd", "watermarks", "backpressure", "cgroups", "swap", "zswap", "page faults"]
principles: ["Start recovering space at a threshold before the supply runs out.", "Moving or compressing less active data saves memory at the price of extra work when that data is needed again."]
mechanisms: ["A background worker starts before reserves are exhausted. Under stronger pressure the requesting thread must help."]
methodology: ["Trace changes in free memory across thresholds and compare background work with reclamation on the allocating thread."]
analogies: []
trade_offs: ["Reclaiming early can avoid a pause but may discard pages that are soon needed again."]
themes: []
personal_reflections: []
related_works: ["Buddy Memory Allocation", "The Jemalloc Memory Allocator", "CPU Cache", "CacheLib", "Watermarks in Stream Processing", "LZ77", "Systems Performance", "BPF Performance Tools", "ELF: Executable and Linkable Format", "Local Inter-Process Communication"]
---

# Linux Memory Reclamation

Linux reclaims physical memory as free pages fall below watermarks. Page tables, folios and multigenerational LRU help account for and select candidates. Swap and zswap trade disk activity or compression work for space, with cgroups imposing additional limits.

---
source: blog/_posts/2026-08-04-velox-memory.md
git_blob: 69f80ab01d1d44d13ec1b94461087368fa2f2597
schema_version: 2
keywords: ["Velox", "memory pools", "memory reservations", "capacity", "custom allocator", "malloc", "memory reclamation", "Presto"]
principles: ["Track local consumption against shared budgets through a hierarchy.", "Reserving the right to use a resource and actually taking possession of it are separate decisions."]
mechanisms: ["Pools reserve capacity before consumers actually allocate the corresponding bytes."]
methodology: ["Follow allocation and deallocation through local pools, their parents and the shared allocator."]
analogies: []
trade_offs: ["Specialized memory management allows explicit reclamation but can introduce contention with many threads."]
themes: []
personal_reflections: []
related_works: ["Velox: The Vector", "Velox: A Simple Application", "Velox: UDFs", "The Jemalloc Memory Allocator", "Buddy Memory Allocation", "Systems Performance"]
---

# Velox: Memory

Velox organizes memory pools in a tree so individual allocations count against larger query budgets. Following an allocation through malloc or a custom allocator separates reserving capacity, obtaining memory, freeing it and reclaiming space under pressure.

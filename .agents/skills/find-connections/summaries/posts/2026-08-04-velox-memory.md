---
source: blog/_posts/2026-08-04-velox-memory.md
git_blob: 69f80ab01d1d44d13ec1b94461087368fa2f2597
keywords: ["Velox", "memory pools", "memory reservations", "capacity", "custom allocator", "malloc", "memory reclamation", "Presto"]
principles: ["Track local consumption against shared budgets through a hierarchy.", "Reserving the right to use a resource and actually taking possession of it are separate decisions."]
---

# Velox: Memory

Velox organizes memory pools in a tree so individual allocations count against larger query budgets. Following an allocation through malloc or a custom allocator separates reserving capacity, obtaining memory, freeing it and reclaiming space under pressure.

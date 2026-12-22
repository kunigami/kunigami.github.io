---
source: blog/_posts/2025-07-26-review-the-hard-parts.md
git_blob: e34fd1591c3f11f3ff8e9ea2f3ad2db0a9f1d48a
schema_version: 2
keywords: ["software architecture", "Neal Ford", "architectural coupling", "service decomposition", "distributed transactions", "data ownership", "orchestration", "partial failure"]
principles: ["Splitting a system into independent units moves some complexity into coordination, especially when only part of a change succeeds.", "Moving a boundary can change where coordination happens without removing the need for it."]
mechanisms: []
methodology: ["Study architectural decisions by identifying how tightly components must change, deploy or run together."]
analogies: []
trade_offs: ["Independent services permit local changes but introduce network and consistency problems across service boundaries."]
themes: ["Distributed transactions", "Coupling and autonomy"]
personal_reflections: []
related_works: []
---

# [Book] Software Architecture - The Hard Parts

Software Architecture: The Hard Parts examines choices about decomposing services, splitting databases and coordinating distributed work. Reducing coupling in one place can create new coordination costs elsewhere, especially when requests partly succeed and data must stay consistent.

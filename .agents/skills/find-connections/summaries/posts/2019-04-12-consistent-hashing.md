---
source: blog/_posts/2019-04-12-consistent-hashing.md
git_blob: 81616491b6099015b525873077ef0d1ce32f4d60
schema_version: 2
keywords: ["consistent hashing", "hash ring", "load balancing", "distributed caches", "Rust", "red-black tree", "content delivery networks"]
principles: ["Assign responsibility by neighboring positions in a stable ordering so adding or removing one participant moves only nearby assignments."]
mechanisms: ["When membership changes only a neighboring interval changes hands."]
methodology: []
analogies: ["Placing machines and keys on a circle turns assignment into a search for the next neighbor."]
trade_offs: []
themes: ["Stable partitioning under change"]
personal_reflections: []
related_works: []
---

# Consistent Hashing

Distributing keys by a remainder can reshuffle almost everything when the number of servers changes. Consistent hashing puts keys and servers on a ring so a change affects only a nearby interval. Rust's ordered collections support lookup.

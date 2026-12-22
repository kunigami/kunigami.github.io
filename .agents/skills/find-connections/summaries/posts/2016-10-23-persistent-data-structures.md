---
source: blog/_posts/2016-10-23-persistent-data-structures.md
git_blob: 9e55a10b58529e8519d6460ced0cae0f7e374cb0
schema_version: 2
keywords: ["persistence", "structural sharing", "immutable lists", "leftist heaps", "binomial heaps", "red-black trees", "OCaml", "Okasaki"]
principles: ["Copy only the path affected by an update and share everything else, keeping older versions usable at a fraction of the copying cost."]
mechanisms: ["Rebuild nodes along the changed path and share untouched subtrees with earlier versions."]
methodology: []
analogies: ["Combining binomial heaps resembles adding binary numbers, with paired trees creating a carry."]
trade_offs: ["Keeping old versions accessible requires new nodes on each modified path."]
themes: []
personal_reflections: []
related_works: []
---

# Persistent Data Structures

Immutable lists, trees and heaps preserve older versions by sharing unchanged substructures. Updating only the affected path avoids a full copy. OCaml implementations include leftist and binomial heaps and red-black trees.

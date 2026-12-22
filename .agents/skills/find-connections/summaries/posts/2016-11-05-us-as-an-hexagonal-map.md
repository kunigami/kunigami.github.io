---
source: blog/_posts/2016-11-05-us-as-an-hexagonal-map.md
git_blob: 6149f09acfb54a27e835c3b33e4b1901fc6cb972
schema_version: 2
keywords: ["tile grid map", "hexagons", "cartography", "integer linear programming", "symmetric difference", "adjacency", "US states"]
principles: ["When changing a representation to equalize visibility, count both the relationships lost and the spurious ones introduced."]
mechanisms: []
methodology: ["Define neighbor relationships on a map and compare them with adjacency in an optimized hexagonal grid."]
analogies: []
trade_offs: ["Equal area makes small states visible but can introduce false neighbors and separate real ones."]
themes: ["Distortion in visual representations"]
personal_reflections: []
related_works: []
---

# US as an hexagonal map

Giving every US state an equal-sized hexagon improves visibility for small states but distorts geography. An integer program places tiles to minimize the set of neighboring pairs lost or introduced by the new layout.

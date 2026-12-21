---
source: blog/_posts/2016-11-05-us-as-an-hexagonal-map.md
git_blob: 6149f09acfb54a27e835c3b33e4b1901fc6cb972
keywords: ["tile grid map", "hexagons", "cartography", "integer linear programming", "symmetric difference", "adjacency", "US states"]
principles: ["When changing a representation to equalize visibility, count both the relationships lost and the spurious ones introduced."]
---

# US as an hexagonal map

Giving every US state an equal-sized hexagon improves visibility for small states but distorts geography. An integer program places tiles to minimize the set of neighboring pairs lost or introduced by the new layout.

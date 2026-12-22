---
source: blog/_posts/2026-06-20-delaunay-triangulation.md
git_blob: c71d4ea5668053df84cf37062c1d84a48b45e8fc
schema_version: 2
keywords: ["Delaunay triangulation", "Bowyer–Watson", "circumcircle", "convex hull", "lifting", "cavity boundary", "Euler's formula", "Codex"]
principles: ["After an insertion, identify the region where a local rule fails and rebuild just that region.", "Lifting points into one more dimension can convert a planar problem into a boundary problem.", "Moving a problem into a larger space can replace a complicated local condition with a familiar geometric one."]
mechanisms: ["Delete affected triangles and reconnect the exposed boundary to the new point."]
methodology: ["Implement incremental insertion and compare an empty-circle rule in the plane with a hull in higher dimensions."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The feeling of novelty raised a question about how much of a previous geometry course the blogger had forgotten."]
related_works: ["On Memory", "On Lifetime", "The Gauss-Lucas Theorem"]
---

# Delaunay Triangulation

Bowyer–Watson inserts a point into a Delaunay triangulation by removing triangles whose circumcircles contain it and retriangulating the resulting cavity. Boundary detection, validation and the connection to three-dimensional convex hulls give different perspectives on the construction.

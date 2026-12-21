---
source: blog/_posts/2026-06-20-delaunay-triangulation.md
git_blob: c71d4ea5668053df84cf37062c1d84a48b45e8fc
keywords: ["Delaunay triangulation", "Bowyer–Watson", "circumcircle", "convex hull", "lifting", "cavity boundary", "Euler's formula", "Codex"]
principles: ["After an insertion, identify the region where a local rule fails and rebuild just that region.", "Lifting points into one more dimension can convert a planar problem into a boundary problem."]
---

# Delaunay Triangulation

Bowyer–Watson inserts a point into a Delaunay triangulation by removing triangles whose circumcircles contain it and retriangulating the resulting cavity. Boundary detection, validation and the connection to three-dimensional convex hulls give different perspectives on the construction.

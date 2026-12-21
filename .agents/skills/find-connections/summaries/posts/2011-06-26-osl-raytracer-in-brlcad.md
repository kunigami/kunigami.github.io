---
source: blog/_posts/2011-06-26-osl-raytracer-in-brlcad.md
git_blob: df739cfbe0a72cf088ddefa0965f289b3411aa38
keywords: ["Cornell box", "BRL-CAD", "OSL", "ray tracing", "interface testing", "scene representation"]
principles: ["A familiar reference scene makes errors introduced at the boundary between two representations easier to spot."]
---

# OSL Ray Tracer using BRL-CAD structs

An interface translates BRL-CAD's scene and intersection data into inputs for an OSL ray tracer. Rendering the familiar Cornell box gives a visual check on the integration of two systems with different internal representations.

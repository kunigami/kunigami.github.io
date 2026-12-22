---
source: blog/_posts/2011-06-26-osl-raytracer-in-brlcad.md
git_blob: df739cfbe0a72cf088ddefa0965f289b3411aa38
schema_version: 2
keywords: ["Cornell box", "BRL-CAD", "OSL", "ray tracing", "interface testing", "scene representation"]
principles: ["A familiar reference scene makes errors introduced at the boundary between two representations easier to spot."]
mechanisms: []
methodology: ["Test an interface between OSL and BRL-CAD on familiar rendered objects to isolate integration errors."]
analogies: []
trade_offs: []
themes: ["Compatibility between independently developed representations"]
personal_reflections: []
related_works: ["Open Shading Language"]
---

# OSL Ray Tracer using BRL-CAD structs

An interface translates BRL-CAD's scene and intersection data into inputs for an OSL ray tracer. Rendering the familiar Cornell box gives a visual check on the integration of two systems with different internal representations.

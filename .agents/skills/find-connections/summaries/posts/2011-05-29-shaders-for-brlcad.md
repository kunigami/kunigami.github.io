---
source: blog/_posts/2011-05-29-shaders-for-brlcad.md
git_blob: c2850872342b393a382920075ff6bbe7cee2bfb9
schema_version: 2
keywords: ["BRL-CAD", "constructive solid geometry", "UV mapping", "RenderMan", "polka dots", "Blender", "mged", "toon shader"]
principles: ["Mapping a curved surface to two coordinates lets a flat pattern wrap around different shapes."]
mechanisms: []
methodology: ["Port a familiar polka-dot pattern to test the renderer's texture coordinates."]
analogies: ["The repeated pattern on a dress provides the model for coloring a surface."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Google Summer of Code 2011"]
---

# Shaders for BRL-CAD

BRL-CAD builds objects by combining solid primitives. Rendering a goblet with a custom polka dot shader turns an idea from RenderMan into an experiment with UV mapping, using surface coordinates to place a flat pattern on a curved object.

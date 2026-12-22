---
source: blog/_posts/2011-05-01-google-summer-of-code-2011.md
git_blob: cff2202d54ef79b31863c86ffae92af6ab99b37e
schema_version: 2
keywords: ["GSoC", "BRL-CAD", "Open Shading Language", "OSL", "ray tracing", "shaders", "computer graphics"]
principles: ["Start at the desired outcome and work backward to avoid exploring paths that cannot affect it."]
mechanisms: []
methodology: ["Trace how a ray reaches a surface to determine where a shading language must enter the renderer."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["An early project proposal involved moving standalone image-processing tools into a library."]
related_works: []
---

# Google Summer of Code 2011

The accepted Google Summer of Code project brings Open Shading Language to BRL-CAD. Tracing light paths backward from the viewer avoids following rays that never reach the eye. Shaders determine what happens at each surface.

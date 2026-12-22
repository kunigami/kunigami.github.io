---
source: blog/_posts/2011-07-10-the-osl-shader.md
git_blob: 446cdb4041acaee0eb4aa8a50f1ee9415a3505c0
schema_version: 2
keywords: ["sh_osl", "reflection", "refraction", "BRL-CAD", "OSL", "shader groups", "hypersampling"]
principles: ["When a local result depends on what lies beyond a surface, follow the outgoing paths and combine their contributions."]
mechanisms: ["Send additional rays along reflected and refracted directions and use the colors they return."]
methodology: []
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The standalone ray tracer provided a starting point for implementing the shader."]
related_works: ["OSL Ray Tracer using BRL-CAD structs"]
---

# The OSL Shader

The sh_osl shader lets BRL-CAD's ray tracer call OSL. Reflection and refraction require following additional rays from the hit point. Combining primitive shaders allows more complex materials to reuse the same rendering machinery.

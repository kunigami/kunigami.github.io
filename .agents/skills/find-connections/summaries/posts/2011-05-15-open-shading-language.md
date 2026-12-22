---
source: blog/_posts/2011-05-15-open-shading-language.md
git_blob: 9e782a985dd3146bc6885040d9cd7e6a84282457
schema_version: 2
keywords: ["OSL", "shader groups", "shader layers", "closures", "ray tracing", "radiance", "frustum"]
principles: ["Describing how a surface responds to light separately from evaluating that response lets different renderers use the same material."]
mechanisms: []
methodology: ["Compare the language specification to the implementation of a sample ray tracer."]
analogies: []
trade_offs: ["Separating materials from rendering makes shaders reusable but requires an interface between the two."]
themes: ["Learning an unfamiliar codebase"]
personal_reflections: []
related_works: []
---

# Open Shading Language

Studying a small ray tracer shows how OSL separates a material's description of light scattering from the renderer that evaluates it. Unexpected colors prompt a comparison between versions of the example and the library.

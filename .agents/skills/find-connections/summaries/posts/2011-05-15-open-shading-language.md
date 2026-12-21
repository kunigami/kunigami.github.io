---
source: blog/_posts/2011-05-15-open-shading-language.md
git_blob: 9e782a985dd3146bc6885040d9cd7e6a84282457
keywords: ["OSL", "shader groups", "shader layers", "closures", "ray tracing", "radiance", "frustum"]
principles: ["Describing how a surface responds to light separately from evaluating that response lets different renderers use the same material."]
---

# Open Shading Language

Studying a small ray tracer shows how OSL separates a material's description of light scattering from the renderer that evaluates it. Unexpected colors prompt a comparison between versions of the example and the library.

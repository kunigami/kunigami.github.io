---
source: blog/_posts/2011-05-22-shaders-written-in-osl.md
git_blob: b33ad7e527d063440c66d46b897ca93080a5b31c
schema_version: 2
keywords: ["OSL", "shader groups", "RGB", "blender.osl", "closures", "random walk", "version mismatch"]
principles: ["Connecting small transformations through named inputs and outputs lets the same components produce different results."]
mechanisms: ["Connect a shader output to another shader's input so the second can use the first result."]
methodology: []
analogies: []
trade_offs: []
themes: ["Composition of reusable components"]
personal_reflections: ["An outdated glass shader complicated testing."]
related_works: ["Open Shading Language"]
---

# Shaders Written in OSL

An outdated shader explains a rendering error. Connecting independent red, green and blue shaders to a blender demonstrates how OSL groups compose reusable layers. A random walk through the scene determines how light contributes to the pixel.

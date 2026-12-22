---
source: blog/_posts/2026-05-02-sobolev-spaces.md
git_blob: 3c68574b52815508d9d76fd47877e9c488c070e5
schema_version: 2
keywords: ["Sobolev spaces", "weak derivatives", "test functions", "integration by parts", "compact support", "absolute value", "ChatGPT"]
principles: ["Define a quantity by its effect on a collection of tests to handle cases where the original pointwise definition fails."]
mechanisms: ["Test an identity against smooth functions to give meaning to a derivative without requiring pointwise differentiability."]
methodology: ["Transfer differentiation to test functions by integration by parts."]
analogies: ["Smoothing a rough function by convolution recalls replacing an image pixel with a neighborhood average."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Functionals"]
---

# Sobolev Spaces

A weak derivative is characterized by integrals against smooth test functions. This lets a function like absolute value have a derivative in a useful sense despite its corner. Exploring this with ChatGPT motivates Sobolev spaces and norms that include derivatives.

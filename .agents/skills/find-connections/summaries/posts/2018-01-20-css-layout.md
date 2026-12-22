---
source: blog/_posts/2018-01-20-css-layout.md
git_blob: 46a719e72922b10cf282d2674c4dcec374d37897
schema_version: 2
keywords: ["CSS", "visual formatting model", "block formatting context", "normal flow", "float", "clear", "z-index", "positioning"]
principles: ["A local layout rule can affect neighboring elements because their final positions depend on the same surrounding context."]
mechanisms: ["Normal flow positions a box relative to the preceding content while other positioning modes can remove it from that flow."]
methodology: ["Compare how block and inline boxes occupy space under different positioning rules."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Notes on how browsers work"]
---

# CSS Layout

The CSS visual formatting model determines the dimensions and positions of boxes representing DOM elements. Following rules for normal flow, floats, positioning and formatting contexts explains interactions that can be hard to predict by tweaking individual properties.

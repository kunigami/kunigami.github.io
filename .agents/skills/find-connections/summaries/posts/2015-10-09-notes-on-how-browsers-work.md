---
source: blog/_posts/2015-10-09-notes-on-how-browsers-work.md
git_blob: d66590f302e4baa6800ee4cb827fa0f964e3823e
schema_version: 2
keywords: ["rendering engine", "DOM", "CSS", "render tree", "layout", "painting", "compositing", "graphics layers"]
principles: ["Separating geometry from drawing and composition lets a change reuse the earlier stages whose outputs are still valid."]
mechanisms: ["The render tree omits parts of the document that do not contribute visible boxes."]
methodology: ["Follow a page through parsing, style resolution, layout and painting to locate the cost of a change."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["An investigation of JavaScript performance led to studying browser internals."]
related_works: []
---

# Notes on how browsers work

Browsers transform HTML and style rules into a DOM, a render tree, positioned boxes and painted layers. Separating layout, painting and compositing explains why different page changes trigger different amounts of work.

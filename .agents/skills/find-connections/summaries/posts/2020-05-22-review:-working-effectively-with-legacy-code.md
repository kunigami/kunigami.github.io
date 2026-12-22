---
source: blog/_posts/2020-05-22-review:-working-effectively-with-legacy-code.md
git_blob: d89114b6f38599a54093bd1e196bb70f33ea8812
schema_version: 2
keywords: ["Michael Feathers", "legacy code", "characterization tests", "seams", "dependency breaking", "Sprout Method", "testability"]
principles: ["When adding tests first requires changing the code, find a small boundary where a dependency can be replaced and existing behavior observed."]
mechanisms: []
methodology: ["Find a seam at which a test can substitute a dependency before modifying production behavior."]
analogies: []
trade_offs: []
themes: ["Characterizing existing behavior", "Breaking circular prerequisites"]
personal_reflections: ["The reviewer sees static classes as one way of encouraging stateless modular code."]
related_works: ["Code Complete 2"]
---

# [Book] Working Effectively With Legacy Code

Michael Feathers's Working Effectively with Legacy Code addresses a circular problem. Changing code safely requires tests, yet adding tests may require changing dependencies. Finding places to substitute collaborators makes existing behavior observable before a larger refactor.

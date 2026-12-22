---
source: blog/_posts/2020-01-04-observable.md
git_blob: 5c3ae2716c78560a8764567bda65c9652f69e99c
schema_version: 2
keywords: ["Observable", "reactive notebooks", "dependency DAG", "spreadsheet", "JavaScript", "generators", "mutable state", "Mike Bostock"]
principles: ["Inferring dependencies from references lets a system update just the affected results in the right order regardless of where definitions appear."]
mechanisms: ["Static references identify which cells need recalculation when a value changes."]
methodology: []
analogies: ["Cells respond to changes in their inputs like spreadsheet formulas."]
trade_offs: ["Importing the latest notebook risks an unexpected change while a private copy requires manual updates."]
themes: []
personal_reflections: []
related_works: ["Introduction to d3.js", "OpenVis Conf 2017", "Async Functions in JavaScript"]
---

# Observable

Observable notebooks infer a dependency graph from references between cells. A change automatically reevaluates affected cells in dependency order, so an interactive visualization can respond to inputs regardless of where its definitions appear on the page.

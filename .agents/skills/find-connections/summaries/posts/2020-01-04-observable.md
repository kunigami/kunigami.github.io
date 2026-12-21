---
source: blog/_posts/2020-01-04-observable.md
git_blob: 5c3ae2716c78560a8764567bda65c9652f69e99c
keywords: ["Observable", "reactive notebooks", "dependency DAG", "spreadsheet", "JavaScript", "generators", "mutable state", "Mike Bostock"]
principles: ["Inferring dependencies from references lets a system update just the affected results in the right order regardless of where definitions appear."]
---

# Observable

Observable notebooks infer a dependency graph from references between cells. A change automatically reevaluates affected cells in dependency order, so an interactive visualization can respond to inputs regardless of where its definitions appear on the page.

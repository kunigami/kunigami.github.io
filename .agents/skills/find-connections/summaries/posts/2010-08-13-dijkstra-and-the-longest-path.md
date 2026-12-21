---
source: blog/_posts/2010-08-13-dijkstra-and-the-longest-path.md
git_blob: b8ca0bba6ebb54fd37b5f2853cebaf9587f23432
keywords: ["Dijkstra", "shortest path", "longest simple path", "integer linear programming", "cycle elimination", "total unimodularity"]
principles: ["Changing what counts as a better path can reward cycles, so the model needs a way to forbid revisits."]
---

# Dijkstra And The Longest Path

A small change in the objective turns shortest paths into the much harder longest simple path problem. Integer programming uses ordering variables to rule out cycles that would otherwise inflate the objective.

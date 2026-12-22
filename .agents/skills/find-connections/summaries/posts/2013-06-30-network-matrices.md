---
source: blog/_posts/2013-06-30-network-matrices.md
git_blob: 551293f89c29ebd3f7e0f393811eef4c6f00761a
schema_version: 2
keywords: ["network matrices", "directed trees", "total unimodularity", "signed paths", "matrix recognition", "Schrijver"]
principles: ["Recognizing an underlying graph representation can certify a matrix property that would be expensive to check one minor at a time."]
mechanisms: ["Each column marks a path with signs indicating agreement with edge directions."]
methodology: ["Reverse the construction of a matrix to ask whether any oriented tree could have generated its columns."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Totally Unimodular Matrices"]
---

# Network Matrices

A network matrix records signed paths in a directed tree. The recognition problem reverses that description, asking whether a given matrix admits a graph representation. This special case helps identify totally unimodular matrices.

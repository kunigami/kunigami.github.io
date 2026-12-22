---
source: blog/_posts/2012-03-31-pgm-lecture-notes-week-2.md
git_blob: 55c4b80d8a41837091d3b325829f9903228f4406
schema_version: 2
keywords: ["context-specific independence", "conditional probability distributions", "noisy OR", "multiplexer CPD", "Markov networks", "I-maps", "log-linear models"]
principles: ["If the value of one input determines which others matter, represent that choice explicitly to avoid enumerating irrelevant combinations."]
mechanisms: ["A decision tree or multiplexer selects a smaller set of relevant inputs for each context."]
methodology: []
analogies: []
trade_offs: ["Compact conditional rules avoid large probability tables but depend on local structure."]
themes: ["Context-specific independence"]
personal_reflections: []
related_works: []
---

# Probabilistic Graphical Model Lecture Notes - Week 2

Conditional probability tables grow quickly with the number of parents. Trees, multiplexers and noisy OR exploit structure to describe the same dependencies more compactly. Undirected Markov networks and log-linear models express interactions through local factors.

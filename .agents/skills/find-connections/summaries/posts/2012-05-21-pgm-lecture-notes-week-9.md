---
source: blog/_posts/2012-05-21-pgm-lecture-notes-week-9.md
git_blob: 7d3265a716cd71a27e0e8d1117ff5dad86d457c0
schema_version: 2
keywords: ["expectation maximization", "EM", "missing at random", "identifiability", "likelihood optimization", "initialization", "latent variables"]
principles: ["Alternate inferring missing information with fitting a model to those estimates. Each step depends on the other, so the starting point matters.", "Convergence of an objective does not guarantee convergence of every parameter.", "Discarding incomplete records can bias results when missingness depends on observed values."]
mechanisms: ["Estimate hidden quantities under current parameters and then update the parameters using those estimates."]
methodology: []
analogies: []
trade_offs: ["Additional fitting iterations can improve training likelihood while overfitting."]
themes: []
personal_reflections: []
related_works: []
---

# Probabilistic Graphical Model Lecture Notes - Week 9

Missing observations complicate maximum likelihood estimation. Expectation maximization alternates between estimating hidden data under the current model and refitting parameters. Different starting guesses can lead to very different solutions.

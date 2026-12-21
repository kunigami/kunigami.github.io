---
source: blog/_posts/2012-05-21-pgm-lecture-notes-week-9.md
git_blob: 7d3265a716cd71a27e0e8d1117ff5dad86d457c0
keywords: ["expectation maximization", "EM", "missing at random", "identifiability", "likelihood optimization", "initialization", "latent variables"]
principles: ["Alternate inferring missing information with fitting a model to those estimates. Each step depends on the other, so the starting point matters."]
---

# Probabilistic Graphical Model Lecture Notes - Week 9

Missing observations complicate maximum likelihood estimation. Expectation maximization alternates between estimating hidden data under the current model and refitting parameters. Different starting guesses can lead to very different solutions.

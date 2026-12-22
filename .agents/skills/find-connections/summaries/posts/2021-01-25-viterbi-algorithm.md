---
source: blog/_posts/2021-01-25-viterbi-algorithm.md
git_blob: a5ee3bd8406395e5bfb7a46731782b69b9bcc35a
schema_version: 2
keywords: ["Viterbi", "hidden Markov model", "HMM", "dynamic programming", "backtracking", "transition probabilities", "Python"]
principles: ["If two histories reach the same state and have identical options from there, only the better history can be part of an optimal solution."]
mechanisms: ["Keep the best predecessor of each state and trace those decisions backward to reconstruct a path."]
methodology: ["Derive a recurrence from the conditional independence of transitions in a hidden Markov model."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Probabilistic Graphical Model Lecture Notes - Week 1"]
---

# Viterbi Algorithm

Viterbi recovers the most likely sequence of hidden states behind a series of observations. Only the best partial path ending in each state can matter later. A Python dynamic program records these choices for reconstruction.

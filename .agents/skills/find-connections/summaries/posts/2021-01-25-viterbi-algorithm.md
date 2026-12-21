---
source: blog/_posts/2021-01-25-viterbi-algorithm.md
git_blob: a5ee3bd8406395e5bfb7a46731782b69b9bcc35a
keywords: ["Viterbi", "hidden Markov model", "HMM", "dynamic programming", "backtracking", "transition probabilities", "Python"]
principles: ["If two histories reach the same state and have identical options from there, only the better history can be part of an optimal solution."]
---

# Viterbi Algorithm

Viterbi recovers the most likely sequence of hidden states behind a series of observations. Only the best partial path ending in each state can matter later. A Python dynamic program records these choices for reconstruction.

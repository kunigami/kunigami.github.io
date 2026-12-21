---
source: blog/_posts/2022-07-23-baum-welch-algorithm-in-python.md
git_blob: cbf5a5b5d27e1f08e225a66a4686e121269f0788
keywords: ["Baum–Welch", "NumPy", "initialization", "hidden Markov models", "expectation maximization", "vector quantization"]
principles: ["Identical starting guesses can leave hidden alternatives indistinguishable. Trying different initial biases tests how strongly the fit depends on the starting point."]
---

# Baum-Welch Algorithm: Python Implementation

A NumPy implementation of Baum–Welch iteratively fits a discrete hidden Markov model to a toy example. Varying the starting parameters illustrates how initialization affects learning. Speech data raises the further question of handling continuous observations.

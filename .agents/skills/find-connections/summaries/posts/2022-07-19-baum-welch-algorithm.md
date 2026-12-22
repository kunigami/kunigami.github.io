---
source: blog/_posts/2022-07-19-baum-welch-algorithm.md
git_blob: eaa138021e94241cf1a105bf4a5fb5f82a26288b
schema_version: 2
keywords: ["Baum–Welch", "hidden Markov model", "expectation maximization", "forward-backward algorithm", "log likelihood", "expected counts"]
principles: ["When individual transitions are hidden, use observations on both sides of each step to estimate how often the transition occurred."]
mechanisms: ["Forward and backward probabilities combine evidence before and after a hidden state."]
methodology: ["Derive parameter updates by expressing hidden transition counts as expectations subject to normalization constraints."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["Sparse previous notes made returning to the subject harder."]
related_works: ["Baum-Welch Algorithm: Python Implementation", "Viterbi Algorithm", "Probabilistic Graphical Model Lecture Notes - Week 9", "Lagrangean Relaxation - Theory"]
---

# Baum-Welch Algorithm: Theory

Baum–Welch learns hidden Markov model parameters from observations without seeing the underlying states. Forward and backward probabilities estimate how often each state and transition was used. Those expected counts guide the next parameter update.

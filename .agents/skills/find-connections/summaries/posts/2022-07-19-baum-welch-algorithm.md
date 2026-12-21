---
source: blog/_posts/2022-07-19-baum-welch-algorithm.md
git_blob: eaa138021e94241cf1a105bf4a5fb5f82a26288b
keywords: ["Baum–Welch", "hidden Markov model", "expectation maximization", "forward-backward algorithm", "log likelihood", "expected counts"]
principles: ["When individual transitions are hidden, use observations on both sides of each step to estimate how often the transition occurred."]
---

# Baum-Welch Algorithm: Theory

Baum–Welch learns hidden Markov model parameters from observations without seeing the underlying states. Forward and backward probabilities estimate how often each state and transition was used. Those expected counts guide the next parameter update.

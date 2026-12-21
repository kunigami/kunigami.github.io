---
source: blog/_posts/2021-02-20-levinson-recursion.md
git_blob: e75a95e9b07b9f51c1d73b86e721576eff5b38fa
keywords: ["Levinson recursion", "Toeplitz matrix", "linear systems", "forward vector", "backward vector", "NumPy"]
principles: ["Repeated structure along a diagonal allows a solution for a smaller system to be extended with a correction when another row and column are added."]
---

# Levinson Recursion

A Toeplitz matrix repeats values along diagonals, so successive subproblems share structure. Levinson recursion uses forward and backward vectors to extend an existing solution instead of solving each larger linear system from scratch.

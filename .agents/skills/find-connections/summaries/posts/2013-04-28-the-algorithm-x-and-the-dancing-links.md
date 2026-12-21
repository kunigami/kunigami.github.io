---
source: blog/_posts/2013-04-28-the-algorithm-x-and-the-dancing-links.md
git_blob: ea26ef5f6981359c00a7c7e4c6b34f62e4ea602c
keywords: ["Algorithm X", "Donald Knuth", "dancing links", "exact cover", "Sudoku", "backtracking", "sparse matrix", "doubly linked lists"]
principles: ["Leaving recovery information in detached elements lets a search undo changes in reverse order without copying its entire state."]
---

# The Algorithm X and the Dancing Links

Algorithm X solves exact cover problems such as Sudoku by trying rows and undoing their effects on failure. Knuth's dancing links leave enough information in detached nodes to restore a sparse matrix in place during backtracking.

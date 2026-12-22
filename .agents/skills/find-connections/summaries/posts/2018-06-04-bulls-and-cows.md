---
source: blog/_posts/2018-06-04-bulls-and-cows.md
git_blob: adafd2ca0621905cde8863598ccff2c1aff82758
schema_version: 2
keywords: ["Bulls and Cows", "MOO", "minimax", "decision tree", "equivalence classes", "search pruning", "Rust"]
principles: ["Judge a question by the possibilities left after its least helpful answer.", "Group choices that lead to equivalent futures and explore just one representative."]
mechanisms: ["A score partitions the remaining secrets by how each would answer the guess."]
methodology: ["Evaluate guesses by their worst possible remaining candidate set, then group symmetric game states."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The blogger found the challenge of implementing the search in Rust worthwhile."]
related_works: []
---

# Bulls and Cows

In Bulls and Cows, each guess partitions the remaining possibilities according to the feedback it could receive. A Rust search minimizes the worst-case depth of the decision tree and avoids repeating work for equivalent choices.

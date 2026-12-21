---
source: blog/_posts/2017-05-22-largest-sets-of-subsequences-in-ocaml.md
git_blob: e4cd606dddd58f820a909a1bd5b36e625ffebd0c
keywords: ["OCaml", "trie", "subsequences", "dictionary search", "prefix pruning", "English spelling", "ggplot2"]
principles: ["Once a partial candidate has no possible completion in a dictionary, discard every longer candidate with that prefix at once."]
---

# Largest sets of subsequences in OCaml

Similar spellings such as tough, though and through motivate finding dictionary words embedded as subsequences of another word. An OCaml trie shares prefixes and prunes impossible matches while searching a large English dictionary.

---
source: blog/_posts/2017-05-22-largest-sets-of-subsequences-in-ocaml.md
git_blob: e4cd606dddd58f820a909a1bd5b36e625ffebd0c
schema_version: 2
keywords: ["OCaml", "trie", "subsequences", "dictionary search", "prefix pruning", "English spelling", "ggplot2"]
principles: ["Once a partial candidate has no possible completion in a dictionary, discard every longer candidate with that prefix at once."]
mechanisms: ["A trie exposes impossible prefixes early enough to avoid exploring their extensions."]
methodology: ["Search a dictionary for subsequences and compare the number of matches for different words."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["A question about the word thorough motivated the search."]
related_works: []
---

# Largest sets of subsequences in OCaml

Similar spellings such as tough, though and through motivate finding dictionary words embedded as subsequences of another word. An OCaml trie shares prefixes and prunes impossible matches while searching a large English dictionary.

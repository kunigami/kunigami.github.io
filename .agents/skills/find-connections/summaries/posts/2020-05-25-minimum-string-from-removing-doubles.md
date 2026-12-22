---
source: blog/_posts/2020-05-25-minimum-string-from-removing-doubles.md
git_blob: 9a9af61cd5613e426ba5645a9d4a20be36fc91cf
schema_version: 2
keywords: ["string reduction", "adjacent duplicates", "greedy algorithm", "exchange argument", "linked list", "constant-time deletion"]
principles: ["A local choice is safe if an optimal sequence can be reordered to make that choice first.", "Removing a pair can expose a new pair at the join."]
mechanisms: ["Removing the middle pair in abba exposes the two outer letters as a new pair."]
methodology: ["Use an exchange argument to justify the first removal and a stack to implement successive choices."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Shortest String From Removing Doubles

Removing adjacent equal characters can expose new pairs, as when deleting the middle of abba. An exchange argument justifies removing the first available pair. Tracking surviving neighbors avoids repeatedly scanning or copying the shrinking string.

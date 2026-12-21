---
source: blog/_posts/2012-09-25-skip-lists-in-python.md
git_blob: 51951a89708534456d7272ae921ec8894226ea59
keywords: ["skip lists", "randomized algorithms", "linked lists", "balanced trees", "probabilistic bounds", "Python"]
principles: ["Promoting a random subset of entries to progressively sparser levels creates shortcuts without explicit rebalancing."]
---

# Skip Lists in Python

Randomly promoting some linked-list nodes creates sparse express lanes for searching an ordered collection. A Python skip list trades deterministic balancing rules for fast expected operations. Experiments and a probability argument examine how long searches take.

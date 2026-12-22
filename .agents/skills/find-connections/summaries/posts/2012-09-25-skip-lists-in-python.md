---
source: blog/_posts/2012-09-25-skip-lists-in-python.md
git_blob: 51951a89708534456d7272ae921ec8894226ea59
schema_version: 2
keywords: ["skip lists", "randomized algorithms", "linked lists", "balanced trees", "probabilistic bounds", "Python"]
principles: ["Promoting a random subset of entries to progressively sparser levels creates shortcuts without explicit rebalancing."]
mechanisms: ["Search travels horizontally at sparse levels and descends when the next jump would overshoot."]
methodology: ["Implement search, insertion and deletion and compare behavior against a linked list."]
analogies: []
trade_offs: ["Random promotion uses extra pointers to shorten expected searches without a deterministic height bound."]
themes: []
personal_reflections: []
related_works: []
---

# Skip Lists in Python

Randomly promoting some linked-list nodes creates sparse express lanes for searching an ordered collection. A Python skip list trades deterministic balancing rules for fast expected operations. Experiments and a probability argument examine how long searches take.

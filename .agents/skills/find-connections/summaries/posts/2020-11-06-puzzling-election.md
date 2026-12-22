---
source: blog/_posts/2020-11-06-puzzling-election.md
git_blob: a28ed04fab2f8302795b19f3554d6dde9cd425de
schema_version: 2
keywords: ["Electoral College", "popular vote", "winner-take-all", "inverse knapsack", "dynamic programming", "US presidential election"]
principles: ["When whole groups count toward a target, a narrow win in one group may be worth more than a large surplus in another."]
mechanisms: []
methodology: ["Compare a rough estimate to an exact optimization model."]
analogies: ["A state won as a unit resembles a knapsack item with a vote cost and a fixed electoral payoff."]
trade_offs: []
themes: ["Threshold effects in representation"]
personal_reflections: []
related_works: ["US as an hexagonal map", "Shortest String From Removing Doubles"]
---

# A Puzzling Election

How few popular votes could win the US presidency under a simplified electoral map? Winner-take-all states turn the question into an inverse knapsack problem. Dynamic programming finds a low-cost combination reaching the electoral vote threshold.

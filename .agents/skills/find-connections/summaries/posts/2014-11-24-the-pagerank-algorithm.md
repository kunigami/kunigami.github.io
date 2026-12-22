---
source: blog/_posts/2014-11-24-the-pagerank-algorithm.md
git_blob: 87d77b641de11aec6b63521e053fd044d21f6e41
schema_version: 2
keywords: ["PageRank", "Markov chains", "stationary distribution", "random surfer", "transition matrix", "irreducibility", "link analysis"]
principles: ["When each participant's influence depends on the influence of its endorsers, look for a distribution that reproduces itself.", "Occasional random jumps keep a walk from getting trapped in a closed group.", "An endorsement from a source with many alternatives carries less individual weight."]
mechanisms: ["Each page divides its weight among outgoing links. Occasional jumps allow movement between disconnected groups."]
methodology: ["Express repeated walks as matrix operations to find a stable ranking."]
analogies: ["A reader randomly following hyperlinks models a probability distribution moving through a directed graph."]
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# The PageRank algorithm

PageRank treats links as votes weighted by the importance of the page casting them. A random surfer's long-run visiting frequencies turn circular dependencies into a Markov chain problem. Random jumps prevent the walk from getting trapped.

---
source: blog/_posts/2018-12-26-de-bruijn-graphs-and-sequences.md
git_blob: 73d78956c8ed59249de43860bda5115159d2a582
schema_version: 2
keywords: ["de Bruijn sequences", "Eulerian circuits", "overlapping words", "cyclic strings", "line graphs", "superpermutations"]
principles: ["Arrange items to share endings and beginnings so a short cyclic record contains every required pattern."]
mechanisms: []
methodology: []
analogies: ["A traversal that uses each edge once represents a cyclic string containing each required word once."]
trade_offs: []
themes: []
personal_reflections: ["A bioinformatics textbook motivated a closer look at these graphs."]
related_works: ["Bioinformatics Algorithms", "Eulerian Circuits"]
---

# De Bruijn Graphs and Sequences

Overlapping strings form the vertices and edges of a de Bruijn graph. An Eulerian tour packs every fixed-length word into a cyclic sequence exactly once. Superpermutations pose a related question about fitting all orderings into one string.

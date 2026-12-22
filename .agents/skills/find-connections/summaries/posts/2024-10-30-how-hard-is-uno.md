---
source: blog/_posts/2024-10-30-how-hard-is-uno.md
git_blob: 74f7e879d804b3670b2162289e8bc6eccb0523c6
schema_version: 2
keywords: ["Uno", "Erik Demaine", "Geography", "maximum matching", "NP-completeness", "line graphs", "cooperative games", "turn skipping"]
principles: ["Adding an adversary can make a problem easier when alternating moves introduce a pairing structure.", "A small change in which moves are legal can invalidate a proof."]
mechanisms: []
methodology: ["Compare cooperative, solitary and adversarial play under precise rules about which cards can follow each other."]
analogies: []
trade_offs: []
themes: ["Modeling choices in game complexity"]
personal_reflections: ["Checking the proof carefully enough to identify a small error in the paper was particularly satisfying."]
related_works: []
---

# The Computational Complexity of Uno

In a simplified model of Uno, choosing a playable card becomes a walk through a graph. Single-player and cooperative versions are NP-complete, yet competitive play reduces to Geography and maximum matching. A rule about skipping turns led to correspondence with Erik Demaine.

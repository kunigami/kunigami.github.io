---
source: blog/_posts/2013-10-01-zippers-and-comonads-in-haskell.md
git_blob: 00025afcc89757fdda5fc2e5723bf0013b9ce737
schema_version: 2
keywords: ["zippers", "comonads", "Haskell", "cellular automata", "neighborhood", "focus", "duplicate"]
principles: ["Recenter the same structure at each position to apply one neighborhood rule everywhere without losing surrounding context."]
mechanisms: ["Pair a focus with enough context to move back to the parent or a neighbor."]
methodology: []
analogies: ["The left and right portions of a list play the role of the context surrounding a focused subtree."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Monads in Haskell - Part I"]
---

# Zippers and Comonads in Haskell

A zipper represents a focused element together with its surroundings. Moving the focus lets the same local rule inspect different neighborhoods. A Haskell comonad extends this idea to updating an entire cellular automaton.

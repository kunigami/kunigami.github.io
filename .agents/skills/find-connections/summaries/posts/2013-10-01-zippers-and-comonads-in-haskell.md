---
source: blog/_posts/2013-10-01-zippers-and-comonads-in-haskell.md
git_blob: 00025afcc89757fdda5fc2e5723bf0013b9ce737
keywords: ["zippers", "comonads", "Haskell", "cellular automata", "neighborhood", "focus", "duplicate"]
principles: ["Recenter the same structure at each position to apply one neighborhood rule everywhere without losing surrounding context."]
---

# Zippers and Comonads in Haskell

A zipper represents a focused element together with its surroundings. Moving the focus lets the same local rule inspect different neighborhoods. A Haskell comonad extends this idea to updating an entire cellular automaton.

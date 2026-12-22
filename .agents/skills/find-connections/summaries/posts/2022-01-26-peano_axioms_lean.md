---
source: blog/_posts/2022-01-26-peano_axioms_lean.md
git_blob: e0c9db754d5aeec329da54ebec6e8e63b23c67ee
schema_version: 2
keywords: ["Peano axioms", "Lean", "Natural Number Game", "induction", "successor", "equality", "formal proof"]
principles: ["Rebuilding familiar arithmetic from a few rules exposes assumptions that ordinary calculations leave implicit."]
mechanisms: []
methodology: ["Define natural numbers from constructors and prove arithmetic identities by induction using a proof assistant."]
analogies: []
trade_offs: []
themes: ["Assumptions hidden in elementary arithmetic"]
personal_reflections: ["Completing machine-checked proofs was a long-standing goal for the blogger."]
related_works: ["Haskell – Algebraic Data Types", "Haskell – Typeclasses", "An Introduction to Agda"]
---

# Peano's Axioms in Lean

Recreating Peano arithmetic in Lean turns familiar facts about natural numbers into explicit proof obligations. Starting with equality and successor axioms, the author builds addition and multiplication properties and encounters incompatible Lean versions.

---
source: blog/_posts/2022-08-01-random-points-in-circumference.md
git_blob: e0bd63b7d1a108859a328cb0f5db7bddde49d0ab
schema_version: 2
keywords: ["uniform sampling", "unit circle", "rejection sampling", "Monte Carlo", "pi", "normal distribution", "polar method"]
principles: ["Sample from a region with rotational symmetry and discard distance from its center to obtain directions with no angular preference."]
mechanisms: ["Discard points outside a disk before using the direction of a remaining point."]
methodology: ["Check a construction by simulation and compare its relation to generating normal samples."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["Looking for a sampling method led the blogger to a construction by von Neumann."]
related_works: []
---

# Random Points in Circumference

Random points in a square can estimate pi by counting how many land in a disk. Rotational symmetry lets points inside the disk yield uniformly distributed directions on its circumference. Related transformations generate normally distributed samples.

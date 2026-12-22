---
source: blog/_posts/2023-11-03-gauss-lucas-theorem.md
git_blob: d863d0970946cd6c80ea30d5d3b04220ed88397f
schema_version: 2
keywords: ["Gauss–Lucas theorem", "polynomial roots", "critical points", "convex hull", "NumPy", "Python", "Ahlfors", "ChatGPT"]
principles: ["The outer boundary of one set of points can constrain where the derived points may occur, even without computing their individual positions."]
mechanisms: []
methodology: ["Generate polynomials, compute the derivative roots and plot both sets against the convex hull."]
analogies: []
trade_offs: []
themes: ["From numerical evidence to geometric conjecture"]
personal_reflections: ["An opportunity to visualize a simple theorem motivated the post."]
related_works: []
---

# The Gauss-Lucas Theorem

The Gauss–Lucas theorem places every root of a polynomial's derivative inside the convex hull of the original roots. The post works through the geometric argument and uses Python experiments to plot the two sets of points.

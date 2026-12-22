---
source: blog/_posts/2021-09-10-z-transform.md
git_blob: 3abd192f9d728da83dd00ddb8a88a14600e7a8cc
schema_version: 2
keywords: ["Z-transform", "difference equations", "transfer function", "region of convergence", "time shift", "leaky integrator", "moving average"]
principles: ["Choose a representation in which a delay becomes multiplication so that a recurrence can be studied as an algebraic equation.", "The same algebraic expression can describe different sequences when convergence conditions differ."]
mechanisms: []
methodology: ["Translate a constant-coefficient difference equation into an algebraic problem and check its region of convergence."]
analogies: ["A recurrence in discrete time plays the role of a differential equation in continuous time, just as the Z-transform has a counterpart in the Laplace transform."]
trade_offs: []
themes: []
personal_reflections: ["A familiar name did not initially prompt the blogger to connect two previously studied transforms."]
related_works: ["Discrete Time Filters", "Discrete Fourier Transforms", "Linear Predictive Coding in Python"]
---

# Z-Transform

The Z-transform converts delayed terms in a difference equation into algebraic factors. Transfer functions and regions of convergence describe the resulting discrete filters. A moving average and leaky integrator give concrete examples.

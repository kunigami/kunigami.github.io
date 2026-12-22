---
source: blog/_posts/2023-07-24-big-floats.md
git_blob: 5dccb046fb29bf619659b4774b9824a41a9a6500
schema_version: 2
keywords: ["IEEE 754", "single precision", "significand", "exponent", "Unix timestamps", "subnormal numbers", "rounding", "endianness"]
principles: ["A fixed number of significant digits makes neighboring representable values farther apart as magnitude grows. A conversion can silently merge distinct inputs."]
mechanisms: []
methodology: ["Map bit patterns onto the real line and test what happens near the largest and smallest representable numbers."]
analogies: []
trade_offs: ["A fixed width allows a wide range of magnitudes at the cost of uneven absolute precision."]
themes: []
personal_reflections: ["Writing about familiar fundamentals still exposed surprises."]
related_works: []
---

# Big Floats

An apparent corruption of Unix timestamps in a system that should leave data unchanged turned out to be rounding. IEEE 754 floating-point values grow farther apart at large magnitudes, so distinct integers can collapse to the same 32-bit float.

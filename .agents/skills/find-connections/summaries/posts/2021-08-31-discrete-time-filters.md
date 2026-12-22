---
source: blog/_posts/2021-08-31-discrete-time-filters.md
git_blob: d788f468d97f19ac338bfd98aff0fd7168b432e8
schema_version: 2
keywords: ["discrete-time filters", "impulse response", "convolution", "moving average", "leaky integrator", "frequency response", "phase delay"]
principles: ["A system that responds consistently across time and adds responses linearly can be characterized by its answer to one impulse.", "Averaging over the past smooths noise but delays the response to change."]
mechanisms: ["Add shifted and scaled copies of the impulse response to obtain the output for a general signal."]
methodology: []
analogies: []
trade_offs: ["A longer moving average suppresses noise but reacts more slowly to a change."]
themes: []
personal_reflections: []
related_works: ["Discrete Fourier Transforms", "Linear Predictive Coding in Python"]
---

# Discrete Time Filters

A linear time-invariant filter is characterized by how it responds to a single impulse. Convolution extends that response to any input. Moving averages and leaky integrators illustrate how smoothing changes frequency content and introduces delay.

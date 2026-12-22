---
source: blog/_posts/2021-12-11-pitch-via-cepstrum.md
git_blob: a4a17c7bbb7d44bb1f3ab867cb462c5db9652a4a
schema_version: 2
keywords: ["pitch detection", "real cepstrum", "SciPy", "FFT", "windowing", "peak detection", "speech analysis"]
principles: ["Use prior knowledge about plausible periods to select a meaningful peak from a noisy set of candidates."]
mechanisms: []
methodology: ["Apply a window to an audio segment, inspect its cepstrum and restrict peak selection to plausible pitch periods."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The ordering of the frequency bins in the FFT output was initially surprising."]
related_works: ["Cepstrum", "Linear Predictive Coding in Python", "Discrete Fourier Transforms"]
---

# Pitch Detection via Cepstrum in Python

A Python pitch detector uses a short window of speech and SciPy's Fourier transform to compute the real cepstrum. Searching for a peak in a plausible range of periods separates vocal excitation from the smoother filter contribution.

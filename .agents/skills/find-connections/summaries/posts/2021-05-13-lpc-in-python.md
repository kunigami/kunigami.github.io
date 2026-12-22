---
source: blog/_posts/2021-05-13-lpc-in-python.md
git_blob: 544ce96bc11aeb1d6a25a712f7240d78adc1e76c
schema_version: 2
keywords: ["linear predictive coding", "LPC", "speech analysis", "WAV", "sample rate", "NumPy", "MATLAB", "normalization"]
principles: ["Estimate the behavior of a signal from the relationship between each sample and its recent history."]
mechanisms: ["A short window of previous samples supplies the predictors for the next sample."]
methodology: ["Compare Python and Octave outputs on the same audio while allowing variation in random components."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Source-Filter Model", "Z-Transform", "Levinson Recursion"]
---

# Linear Predictive Coding in Python

Linear predictive coding estimates a speech filter by predicting samples from earlier samples. Python and NumPy examples follow audio from WAV representation and normalization through estimation, with comparisons to a MATLAB implementation.

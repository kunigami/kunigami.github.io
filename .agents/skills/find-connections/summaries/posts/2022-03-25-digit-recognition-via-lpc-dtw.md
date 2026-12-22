---
source: blog/_posts/2022-03-25-digit-recognition-via-lpc-dtw.md
git_blob: f94a65528fd7b73d6420c64e1e3aeda9330f182f
schema_version: 2
keywords: ["speech recognition", "spoken digits", "LPC", "FastDTW", "silence trimming", "feature extraction", "lossy compression"]
principles: ["Discarding detail can improve matching when the discarded variation obscures the differences that distinguish the classes."]
mechanisms: ["A prediction model represents short frames and time warping aligns different speaking rates."]
methodology: ["Compare recognition experiments after changing the alignment, trimming silence and varying the audio features."]
analogies: []
trade_offs: ["Removing silence can improve matching but overly aggressive trimming can remove speech."]
themes: []
personal_reflections: []
related_works: []
---

# Single Digit Speech Recognition via LPC + DTW

Experiments matching recordings of the author's spoken digits compare raw audio, silence trimming and linear predictive coding with FastDTW. The lossy LPC representation unexpectedly improves matching accuracy as well as reducing computation on this small dataset.

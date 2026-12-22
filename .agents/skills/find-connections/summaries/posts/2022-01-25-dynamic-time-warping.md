---
source: blog/_posts/2022-01-25-dynamic-time-warping.md
git_blob: b72173837c707908125f3fb1e188c566054093d8
schema_version: 2
keywords: ["dynamic time warping", "FastDTW", "time series alignment", "windowing", "dynamic programming", "Wagner–Fischer", "edit distance"]
principles: ["A rough alignment can guide a much narrower search at full resolution while accommodating shifts a fixed window would miss."]
mechanisms: ["A coarse alignment guides the finer search toward a narrow region of candidate pairs."]
methodology: []
analogies: ["A path through pairs of time samples resembles an edit-distance alignment between words."]
trade_offs: ["A narrow search window saves work but can exclude a valid timing shift."]
themes: []
personal_reflections: []
related_works: []
---

# Dynamic Time Warping

Dynamic time warping aligns similar signals spoken at different speeds by allowing local stretches in time. FastDTW uses a coarse alignment to narrow the detailed search. Experiments compare it with a fixed window that can miss large shifts.

---
source: blog/_posts/2022-05-28-puzzling-calendar.md
git_blob: 3bb3dabf22e4541946d645353e757289c36928ed
schema_version: 2
keywords: ["A-Puzzle-A-Day", "calendar puzzle", "tiling", "brute force", "precomputation", "polygon tracing", "Python", "JavaScript"]
principles: ["When the set of future questions is small and known, solve them in advance and make each later request a lookup."]
mechanisms: []
methodology: ["Estimate the space of calendar configurations, solve tilings and examine the distribution of solutions."]
analogies: []
trade_offs: ["Precomputing every date consumes storage and setup time but avoids solving each time the calendar changes."]
themes: []
personal_reflections: ["The blogger debated whether the small set of possible requests justified eager computation."]
related_works: []
---

# A Puzzling Calendar

A wooden calendar puzzle asks for a tiling that leaves today's month and day visible. A Python solver searches piece placements and explores precomputing solutions. JavaScript turns occupied grid cells into polygons for a display that changes daily.

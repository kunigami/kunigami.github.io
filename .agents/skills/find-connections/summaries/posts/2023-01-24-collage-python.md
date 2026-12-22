---
source: blog/_posts/2023-01-24-collage-python.md
git_blob: 88054b928e7ef2422492d797ae9cb33ab7115611
schema_version: 2
keywords: ["Pillow", "image collage", "cropping", "orientation", "aspect ratio", "pixels", "Python", "library selection"]
principles: ["Fitting varied inputs into uniform slots requires deciding what can be cropped and what must retain its proportions.", "Learning a general tool spreads its initial cost over future projects."]
mechanisms: []
methodology: ["Compare choices of library, image orientation, physical dimensions and output resolution."]
analogies: []
trade_offs: ["Equal cells simplify layout but force a decision between cropping and leaving unused space."]
themes: []
personal_reflections: ["Sharing travel photos in annual retrospectives motivated building the collage tool.", "A tool built for annual retrospectives turned out to be useful for comparing charts in technical articles as well."]
related_works: ["Introduction to the R language for programmers", "Watermarks in Stream Processing"]
---

# A Collage Maker In Python

Making annual travel photo collages motivates a Python tool using Pillow. Automatic orientation, resizing, cropping and layout must accommodate different aspect ratios. The search for a library also raises the value of learning tools reusable across projects.

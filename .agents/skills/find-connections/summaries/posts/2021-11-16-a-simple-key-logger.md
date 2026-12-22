---
source: blog/_posts/2021-11-16-a-simple-key-logger.md
git_blob: 0d7325da023aaf1d56335143e3d1564f7bf44262
schema_version: 2
keywords: ["macOS", "keyboard activity", "Electron", "Plotly", "histogram", "event-driven programming", "data visualization"]
principles: ["The events an instrument can count directly may be a poor proxy for the activity of interest, especially when one action can produce many outcomes."]
mechanisms: []
methodology: ["Compare the activity one hopes to measure with the events the system actually reports."]
analogies: []
trade_offs: []
themes: ["Measurement bias", "Interpreting undocumented observations"]
personal_reflections: []
related_works: []
---

# A Simple Key Logger for MacOS

A first macOS and Electron project divides a keyboard activity visualization between a background process and a frontend. The author reflects on platform-specific event handling and why individual keystrokes do not correspond directly to words typed.

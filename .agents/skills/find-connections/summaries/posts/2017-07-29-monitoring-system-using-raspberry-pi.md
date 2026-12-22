---
source: blog/_posts/2017-07-29-monitoring-system-using-raspberry-pi.md
git_blob: 56caeb1dab70d91ae80b48fa88a51b702491a258
schema_version: 2
keywords: ["Raspberry Pi", "Node.js", "camera module", "HTTP", "snapshots", "home monitoring"]
principles: ["Exposing a local device through a request interface lets a distant client use it without knowing how the hardware works."]
mechanisms: ["A Node.js service handles remote requests and coordinates camera capture on the Raspberry Pi."]
methodology: []
analogies: []
trade_offs: []
themes: []
personal_reflections: ["A friend's way of watching an apartment during a vacation inspired the project."]
related_works: ["Domestic server using Raspberry Pi"]
---

# Monitoring System using Raspberry Pi

Adding a camera to a Raspberry Pi home server enables remote snapshots. A Node.js application ties HTTP requests to the camera and makes the resulting still photos available through a browser.

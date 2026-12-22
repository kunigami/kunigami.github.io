---
source: blog/_posts/2022-12-29-watermarks.md
git_blob: d50e7e232918b335a930a3f2801f89f06447d86d
schema_version: 2
keywords: ["watermarks", "event time", "timestamp frontiers", "late data", "punctuations", "Apache Flink", "Cloud Dataflow", "garbage collection"]
principles: ["A lower bound on what can still arrive tells a system both when to release an answer and when to forget old state."]
mechanisms: ["A frontier tells operators which older results can be emitted and which records can be retired."]
methodology: ["Compare how Flink and Cloud Dataflow collect and communicate progress in event time."]
analogies: []
trade_offs: ["Central coordination adds communication and storage delays to progress reporting."]
themes: []
personal_reflections: []
related_works: ["Streaming Systems", "Designing Data Intensive Applications"]
---

# [Paper] Watermarks in Stream Processing

A watermark expresses how far an out-of-order stream has progressed in event time. It helps decide when a result is ready and when old state can be discarded. Flink propagates progress with events, while Cloud Dataflow coordinates it centrally.

---
source: blog/_posts/2022-07-26-review-streaming-systems.md
git_blob: 94dd99d2a3e595305e5876c2ec2d210220a222b3
schema_version: 2
keywords: ["Streaming Systems", "Tyler Akidau", "event time", "processing time", "windows", "watermarks", "triggers", "accumulation modes", "streams and tables"]
principles: ["Separate which observations belong together from when their result is released and how later corrections are incorporated.", "A changing table can be expressed as a history of updates and reconstructed by applying them.", "A policy for revising results allows a system to act before all observations arrive."]
mechanisms: ["Event-time windows group records by when they occurred while triggers determine when to publish partial results."]
methodology: ["Ask what is computed, where in event time, when results appear and how later changes combine."]
analogies: ["A table resembles data at rest and a stream resembles data in motion."]
trade_offs: ["Waiting longer can admit late events but delays the first usable answer."]
themes: []
personal_reflections: []
related_works: ["Designing Data Intensive Applications"]
---

# [Book] Streaming Systems

Streaming Systems by Akidau, Chernyak and Lax examines how to compute results when data keeps arriving. Windows, watermarks, triggers and accumulation policies separate which events belong together from when to publish or revise a result.

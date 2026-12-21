---
source: blog/_posts/2026-04-28-book-flink.md
git_blob: c2ba9126902eaec775c3881f71a50b496b1ee435
keywords: ["Apache Flink", "stream processing", "keyed state", "operator state", "watermarks", "late events", "checkpointing", "exactly-once output"]
principles: ["A recovery guarantee must cover both internal progress and externally visible effects. Restoring only one side can repeat or lose work."]
---

# [Book] Stream Processing with Apache Flink

Stream Processing with Apache Flink connects the architecture of distributed operators to the programming API. Watermarks guide late event handling, keyed state follows partitions, and checkpoints must cooperate with output systems to provide end-to-end exactly-once behavior.

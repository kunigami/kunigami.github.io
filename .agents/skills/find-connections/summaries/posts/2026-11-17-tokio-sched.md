---
source: blog/_posts/2026-11-17-tokio-sched.md
git_blob: ebd51156d0317675b1f70727471057f8444af476
schema_version: 2
keywords: ["Tokio", "Rust", "work stealing", "worker threads", "local queues", "global queue", "task scheduling", "parking", "wakers"]
principles: ["Let idle workers claim part of another worker's backlog to balance uneven demand without a central dispatcher."]
mechanisms: ["Local queues keep work near a worker while stealing redistributes a backlog when a peer becomes idle."]
methodology: ["Trace a task through enqueuing, suspension, notification and eventual resumption."]
analogies: ["Tokio's runtime recalled the combination of Folly coroutines with an I/O executor."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Tokio: Overview", "Asynchronous I/O Overview", "Effective Modern C++", "Folly Coroutines", "Folly Executors", "CPU Cache"]
---

# Tokio: Scheduling

Tokio schedules tasks without a central coordinator. Workers draw from local and shared queues, steal work when idle and park when there is nothing to run. Waking a suspended task makes it eligible to be polled again.

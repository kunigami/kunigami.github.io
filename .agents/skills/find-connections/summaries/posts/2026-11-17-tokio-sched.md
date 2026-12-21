---
source: blog/_posts/2026-11-17-tokio-sched.md
git_blob: ebd51156d0317675b1f70727471057f8444af476
keywords: ["Tokio", "Rust", "work stealing", "worker threads", "local queues", "global queue", "task scheduling", "parking", "wakers"]
principles: ["Let idle workers claim part of another worker's backlog to balance uneven demand without a central dispatcher."]
---

# Tokio: Scheduling

Tokio schedules tasks without a central coordinator. Workers draw from local and shared queues, steal work when idle and park when there is nothing to run. Waking a suspended task makes it eligible to be polled again.

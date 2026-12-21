---
source: blog/_posts/2025-06-07-folly-executors.md
git_blob: 9e4b93369ec56b0a4d343d2891caa332d935952e
keywords: ["Folly", "InlineExecutor", "CPUThreadPoolExecutor", "IOThreadPoolExecutor", "EventBase", "TimerFD", "thread pools"]
principles: ["Separating a task from the policy for running it lets the same task execute immediately, wait for a worker or respond to an event."]
---

# Folly Executors

Folly executors separate work from the policy for running it. Inline execution, a CPU thread pool and an I/O event loop suit different tasks. A timer example shows how a promise can trigger work on another executor.

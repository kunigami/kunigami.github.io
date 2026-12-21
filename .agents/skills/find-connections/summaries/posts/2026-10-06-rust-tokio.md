---
source: blog/_posts/2026-10-06-rust-tokio.md
git_blob: 7d00bd3964c023599e2274d940a9a8f920cd3a60
keywords: ["Tokio", "Rust", "async await", "Future", "Poll", "Waker", "runtime", "task suspension", "concurrency"]
principles: ["Preserve progress when work must pause and arrange to be notified when another attempt could succeed."]
---

# Tokio: Overview

Following a sleep call through Tokio explains what Rust's async runtime does. A future retains state between polls, returns control while waiting and can be woken when ready. Multiple tasks illustrate the difference between concurrency and parallel execution.

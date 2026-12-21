---
source: blog/_posts/2025-11-01-coroutine-lifetimes.md
git_blob: 71b4acddbc4525c905e16e7af14bdce8ad839874
keywords: ["Folly coroutines", "lambda captures", "coroutine frames", "SemiFuture", "deferred execution", "dangling references", "object lifetime"]
principles: ["Copying a value into a temporary owner offers no protection if deferred work retains a reference to that owner after it disappears."]
---

# Folly Coroutines: Lifetimes

A deferred Folly coroutine may run after a referenced object, its enclosing instance or a lambda closure has been destroyed. Even capturing by value can leave a dangling dependency on the closure. Owning arguments in the coroutine frame changes their lifetime.

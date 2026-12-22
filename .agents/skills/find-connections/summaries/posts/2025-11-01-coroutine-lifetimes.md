---
source: blog/_posts/2025-11-01-coroutine-lifetimes.md
git_blob: 71b4acddbc4525c905e16e7af14bdce8ad839874
schema_version: 2
keywords: ["Folly coroutines", "lambda captures", "coroutine frames", "SemiFuture", "deferred execution", "dangling references", "object lifetime"]
principles: ["Copying a value into a temporary owner offers no protection if deferred work retains a reference to that owner after it disappears."]
mechanisms: ["A reference retained by a suspended task can outlive the object whose method created it."]
methodology: ["Trace when a deferred task first runs relative to destruction of a temporary or a lambda closure."]
analogies: []
trade_offs: []
themes: ["Ownership across asynchronous boundaries"]
personal_reflections: []
related_works: ["Folly Coroutines", "Customization Point Objects in C++"]
---

# Folly Coroutines: Lifetimes

A deferred Folly coroutine may run after a referenced object, its enclosing instance or a lambda closure has been destroyed. Even capturing by value can leave a dangling dependency on the closure. Owning arguments in the coroutine frame changes their lifetime.

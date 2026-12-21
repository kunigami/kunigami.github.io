---
source: blog/_posts/2024-06-03-coroutines-in-cpp.md
git_blob: e349a109b2cafc2c3da710da5745903fd9b41aa6
keywords: ["C++20", "coroutines", "co_await", "co_yield", "co_return", "promise_type", "coroutine_handle", "awaitable", "suspension"]
principles: ["Separating the decision to pause from the mechanism for resuming lets a language support different scheduling policies through the same syntax."]
---

# Coroutines in C++ - The API

C++20 coroutines supply hooks for suspension and resumption. The return type selects a promise, a handle refers to the suspended computation and an awaitable decides whether to pause. Implementing these pieces clarifies what co_await, co_yield and co_return do.

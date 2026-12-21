---
source: blog/_posts/2024-03-01-understanding-call-once-in-cpp.md
git_blob: a956c1bf07825ace40235e8a309523b5ec58920a
keywords: ["std::call_once", "once_flag", "futex", "thread safety", "Folly", "exceptions", "benchmarking", "ChatGPT"]
principles: ["Separate the rare competing attempts to initialize a resource from the frequent checks after success.", "Only mark the work complete when it succeeds so another caller can retry after failure."]
---

# Understanding std::call_once() in C++

C++ call_once lets competing threads initialize shared state exactly once, with retries after exceptions. Benchmarks compare lock and futex implementations with Folly and GCC. Avoiding synchronization work after successful initialization matters greatly for repeated calls.

---
source: blog/_posts/2024-03-01-understanding-call-once-in-cpp.md
git_blob: a956c1bf07825ace40235e8a309523b5ec58920a
schema_version: 2
keywords: ["std::call_once", "once_flag", "futex", "thread safety", "Folly", "exceptions", "benchmarking", "ChatGPT"]
principles: ["Separate the rare competing attempts to initialize a resource from the frequent checks after success.", "Only mark the work complete when it succeeds so another caller can retry after failure.", "Variation between measurement setups can outweigh the apparent advantage of an optimization."]
mechanisms: ["A completion flag makes later calls cheap while failed initialization permits a retry."]
methodology: ["Implement and benchmark several approaches, accounting for repeated successful calls and exceptions during initialization."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The simple lock performed surprisingly well and variation across setups made the fastest implementation difficult to identify."]
related_works: []
---

# Understanding std::call_once() in C++

C++ call_once lets competing threads initialize shared state exactly once, with retries after exceptions. Benchmarks compare lock and futex implementations with Folly and GCC. Avoiding synchronization work after successful initialization matters greatly for repeated calls.

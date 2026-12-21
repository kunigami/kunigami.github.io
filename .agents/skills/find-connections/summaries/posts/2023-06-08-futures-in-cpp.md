---
source: blog/_posts/2023-06-08-futures-in-cpp.md
git_blob: eda682ce800d4a1c439383fae3344595d9766c3d
keywords: ["C++", "std::future", "std::async", "std::packaged_task", "std::promise", "readiness", "exceptions"]
principles: ["Separate who starts a computation from who reports its eventual result so the same interface can represent different execution policies."]
---

# Futures in C++

A C++ future lets the consumer of a result wait independently of the producer. Comparing async, packaged_task and promise separates launching work from storing its outcome. The same channel can report readiness or propagate an exception.

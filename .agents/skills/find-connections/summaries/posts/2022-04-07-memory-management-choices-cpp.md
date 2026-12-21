---
source: blog/_posts/2022-04-07-memory-management-choices-cpp.md
git_blob: b6b64168a02b93a424f5e414a6fa8c670babaa39
keywords: ["C++", "pass by value", "references", "raw pointers", "smart pointers", "optional values", "ownership transfer"]
principles: ["Choose an interface that tells callers whether an input can be absent, modified or retained beyond the call."]
---

# Memory Management Choices in C++

Choosing how to pass or return a C++ value depends on whether the recipient can modify it, keep it, own it or receive nothing. Examples weigh copies, references, optional values and smart pointers against clarity and local conventions.

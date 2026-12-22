---
source: blog/_posts/2022-06-10-smart-pointers-cpp.md
git_blob: 1cb07e6ec082d80d770c0bd483414e0e41376083
schema_version: 2
keywords: ["C++", "unique_ptr", "shared_ptr", "weak_ptr", "reference counting", "ownership cycles", "destructors"]
principles: ["Local counts cannot distinguish an unreachable cycle from objects still in use. A link that does not claim ownership can break the cycle."]
mechanisms: ["A unique pointer transfers ownership while a shared pointer counts owners. A weak observer can refer to an object without extending its lifetime."]
methodology: []
analogies: []
trade_offs: ["Shared ownership simplifies some lifetime decisions but introduces bookkeeping and cycles."]
themes: []
personal_reflections: []
related_works: []
---

# Smart Pointers in C++

Implementing simplified unique_ptr and shared_ptr clarifies how constructors, assignment and destruction enforce ownership. Reference counts allow sharing but can keep an unreachable cycle alive. A weak reference can break the cycle.

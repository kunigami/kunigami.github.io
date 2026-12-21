---
source: blog/_posts/2022-06-10-smart-pointers-cpp.md
git_blob: 1cb07e6ec082d80d770c0bd483414e0e41376083
keywords: ["C++", "unique_ptr", "shared_ptr", "weak_ptr", "reference counting", "ownership cycles", "destructors"]
principles: ["Local counts cannot distinguish an unreachable cycle from objects still in use. A link that does not claim ownership can break the cycle."]
---

# Smart Pointers in C++

Implementing simplified unique_ptr and shared_ptr clarifies how constructors, assignment and destruction enforce ownership. Reference counts allow sharing but can keep an unreachable cycle alive. A weak reference can break the cycle.

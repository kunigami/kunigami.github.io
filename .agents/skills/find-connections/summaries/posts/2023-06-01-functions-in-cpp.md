---
source: blog/_posts/2023-06-01-functions-in-cpp.md
git_blob: c7b6e1ca637c95cac50a260a6ea65b5711e9d778
schema_version: 2
keywords: ["C++", "std::function", "type erasure", "function pointers", "functors", "lambdas", "callable objects"]
principles: ["Wrap objects with different internal representations behind the single operation their consumers need."]
mechanisms: ["Type erasure hides the stored callable behind a fixed invocation signature."]
methodology: ["Compare function pointers, lambdas and callable objects by implementing a common wrapper."]
analogies: []
trade_offs: []
themes: ["Representation and interface"]
personal_reflections: []
related_works: ["Effective Modern C++", "Von Neumann Architecture"]
---

# Function Objects in C++

C++ function pointers, functors and lambdas all support call syntax but differ in how they carry state. Building a simplified std::function illustrates how type erasure gives callers one interface to objects with different concrete types.

---
source: blog/_posts/2022-10-25-review-effective-modern-cpp.md
git_blob: 103f64947b25167113362dbf7db028df36f24734
schema_version: 2
keywords: ["Scott Meyers", "Effective Modern C++", "type deduction", "perfect forwarding", "universal references", "lambdas", "smart pointers", "overload resolution"]
principles: ["A very general fallback can win a selection intended for a specialized case unless its eligibility is constrained."]
mechanisms: []
methodology: ["Trace how type deduction and overload selection change with the expression passed to an interface."]
analogies: []
trade_offs: ["Compile-time evaluation restricts familiar ways of instrumenting code for debugging."]
themes: ["Deduced types", "Ownership and forwarding", "Asynchronous execution"]
personal_reflections: []
related_works: ["Smart Pointers in C++", "Move Semantics in C++", "Namespace Jailing"]
---

# [Book] Effective Modern C++

Scott Meyers's Effective Modern C++ explains how type deduction, smart pointers, lambdas and move semantics interact. Examples show how a seemingly general forwarding overload can capture calls intended for another function and why it needs constraints.

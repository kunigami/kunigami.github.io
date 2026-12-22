---
source: blog/_posts/2012-08-28-the-visitor-pattern-and-vtables-in-c++.md
git_blob: dab62715da1c402d2c059c6f963bcf1fd3836f97
schema_version: 2
keywords: ["Visitor pattern", "vtables", "double dispatch", "Java", "C++", "instanceof", "dynamic dispatch"]
principles: ["Two successive dispatch decisions can choose behavior based on the runtime types of both participants."]
mechanisms: ["The visited object calls back into a visitor with its own concrete type."]
methodology: ["Compare the same visitor in Java and C++ and trace which method a virtual call selects."]
analogies: []
trade_offs: []
themes: ["Runtime dispatch and extensibility"]
personal_reflections: []
related_works: []
---

# The Visitor pattern and Vtables in C++

Choosing an operation based on the runtime types of two objects leads from Java instanceof checks to the Visitor pattern. C++ virtual tables explain why a single virtual call dispatches on only one object and how two calls cooperate.

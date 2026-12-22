---
source: blog/_posts/2025-08-17-cpp-concepts.md
git_blob: 41e734f736c4f6f856419b50b9bc8600ea53c125
schema_version: 2
keywords: ["C++20", "concepts", "requires expressions", "template constraints", "overload resolution", "type traits", "enable_if"]
principles: ["Making requirements explicit allows a system to reject unsuitable choices early and select a more specific choice when several apply."]
mechanisms: ["Composing requirements allows a more specialized overload to be chosen when its constraints subsume another's."]
methodology: ["Compare alternative constraints by examining the operations a candidate type must support."]
analogies: []
trade_offs: []
themes: ["Expressing intent in type systems"]
personal_reflections: []
related_works: []
---

# C++ Concepts

C++20 concepts express requirements on template arguments directly. Composing named constraints lets the compiler select the more specific overload when several apply. Examples compare readability and diagnostics with traditional type traits and enable_if.

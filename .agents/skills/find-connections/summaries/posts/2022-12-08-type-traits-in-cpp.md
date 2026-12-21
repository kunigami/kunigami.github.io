---
source: blog/_posts/2022-12-08-type-traits-in-cpp.md
git_blob: f3a86b774cbe3bb8d13a0e2784ea317a22f7b5b0
keywords: ["C++", "type traits", "template specialization", "metaprogramming", "overload resolution", "type predicates", "std::decay", "enable_if"]
principles: ["Turning questions about types into compile-time values lets a program select an implementation before it runs."]
---

# Type Traits in C++

C++ type traits turn questions about types into compile-time values or new types. Template specialization and aliases support selecting overloads, adding or removing qualifiers and modeling the conversions that occur when passing arguments by value.

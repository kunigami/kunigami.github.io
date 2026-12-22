---
source: blog/_posts/2023-02-15-review-effective-cpp.md
git_blob: 8d4cd29ac45b7d1f841f8e0db2b9033e39316bd2
schema_version: 2
keywords: ["Scott Meyers", "Effective C++", "const correctness", "RAII", "copy construction", "inheritance", "templates", "resource management"]
principles: ["Encoding intended use in an interface lets the compiler catch mistakes that callers might otherwise have to remember to avoid."]
mechanisms: []
methodology: ["Compare recommendations for class construction, initialization and constness with newer C++ idioms."]
analogies: []
trade_offs: []
themes: ["Making correct use of an interface easier"]
personal_reflections: ["The reviewer got more from Effective Modern C++ than from the earlier book."]
related_works: ["Effective Modern C++", "Type Traits in C++"]
---

# [Book] Effective C++

Scott Meyers's Effective C++ collects design rules about const correctness, object construction, resource management, inheritance and templates. Small examples show how choices in a class interface affect the mistakes its callers can make.

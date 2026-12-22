---
source: blog/_posts/2011-09-25-haskell-algebraic-data-types.md
git_blob: 15dfc0cd6a458f3fd7b07b15573c41e4b4b4e299
schema_version: 2
keywords: ["Haskell", "algebraic data types", "record syntax", "sum types", "product types", "recursive types", "type constructors"]
principles: ["Combining fields describes what must coexist. Offering alternative constructors describes which possibilities exclude one another.", "A type can describe arbitrarily deep structures with finitely many construction rules."]
mechanisms: ["A recursive constructor embeds smaller values of the same type."]
methodology: []
analogies: ["C++ structs illustrate products of fields while enums and unions help explain alternative constructors."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Haskell"]
---

# Haskell – Algebraic Data Types

Haskell's algebraic data types combine fields in records and alternatives in constructors. Examples translate familiar structs, enums and unions into one notation, then use parameters and recursion to describe containers of varying sizes and element types.

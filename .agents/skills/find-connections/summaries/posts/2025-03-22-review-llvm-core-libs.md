---
source: blog/_posts/2025-03-22-review-llvm-core-libs.md
git_blob: 3e1bf720a2883b8c6504f4850bde4256cb0b7e27
schema_version: 2
keywords: ["LLVM", "Clang", "intermediate representation", "lexical analysis", "optimization passes", "code generation", "JIT compilation", "static analysis"]
principles: ["A common intermediate form allows different input languages and output machines to share the transformations in between.", "Separating producers and consumers around a common format reduces the number of translations needed."]
mechanisms: []
methodology: ["Trace a program from lexical and semantic analysis through a shared intermediate form to emitted machine instructions."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The reviewer was most interested in the division between front end, intermediate representation and back end."]
related_works: []
---

# [Book] Getting Started with LLVM Core Libraries

Getting Started with LLVM Core Libraries follows source code through Clang's lexical, syntactic and semantic analysis into LLVM's intermediate representation, optimization passes and machine code. The notes also cover just-in-time execution and static analysis tools.
